# SPDX-License-Identifier: GPL-3.0-or-later
"""Exercise OCI callbacks in disposable user Shepherds, never the system daemon."""

import argparse
import os
from pathlib import Path
import subprocess
import tempfile
import time


parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("shepherd", type=Path)
parser.add_argument("herd", type=Path)
parser.add_argument("fixtures", type=Path)
parser.add_argument("guard", type=Path)
args = parser.parse_args()
if os.geteuid() == 0:
    raise SystemExit("Run this private-instance regression as an ordinary user")
args.shepherd = args.shepherd.resolve()
args.herd = args.herd.resolve()
args.fixtures = args.fixtures.resolve()
args.guard = args.guard.resolve()
marker = args.fixtures / "helper-pids"


def wait_for(predicate, process, timeout=10):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if predicate():
            return
        if process.poll() is not None:
            raise AssertionError(f"Private Shepherd exited with {process.returncode}")
        time.sleep(0.05)
    raise TimeoutError("Private Shepherd fixture did not become ready")


for case in ("unsafe", "fixed", "live-guard"):
    home = Path(tempfile.mkdtemp(prefix=f"{case}-", dir=args.fixtures))
    marker.unlink(missing_ok=True)
    socket = home / "socket"
    config = args.fixtures / ("fixed.scm" if case == "fixed" else "unsafe.scm")
    env = {
        "HOME": str(home), "LANG": "C", "LC_ALL": "C",
        "PATH": "/run/current-system/profile/bin",
        "GUILE_AUTO_COMPILE": "0",
    }
    for kind in ("CONFIG", "CACHE", "DATA", "STATE", "RUNTIME"):
        directory = home / kind.lower()
        directory.mkdir(mode=0o700)
        env[f"XDG_{kind}_{'DIR' if kind == 'RUNTIME' else 'HOME'}"] = str(directory)

    with (home / "console.log").open("w") as output:
        process = subprocess.Popen(
            [str(args.shepherd), "--socket", str(socket), "--config", str(config),
             "--logfile", str(home / "shepherd.log")],
            env=env, stdout=output, stderr=subprocess.STDOUT,
            start_new_session=True,
        )
        try:
            wait_for(socket.exists, process)

            def herd(*command):
                result = subprocess.run(
                    [str(args.herd), "--socket", str(socket), *command],
                    env=env, capture_output=True, text=True, timeout=10,
                )
                with (home / "commands.log").open("a") as log:
                    log.write(f"{command!r}: {result.returncode}\n{result.stdout}{result.stderr}\n")
                return result

            initial = herd("status", "oci-probe")
            assert initial.returncode == 0, (home, initial.stdout, initial.stderr)
            if case == "live-guard":
                for _ in range(2):
                    installed = herd("eval", "root", f'(primitive-load "{args.guard}")')
                    assert installed.returncode == 0, (home, installed.stdout, installed.stderr)
            if case != "unsafe":
                pulled = herd("pull", "oci-probe")
                assert pulled.returncode == 0, (home, pulled.stdout, pulled.stderr)
                wait_for(marker.exists, process)
                assert process.pid not in [int(value) for value in marker.read_text().split()]
                marker.unlink()

            stopped = herd("stop", "oci-probe")
            if case == "unsafe":
                process.wait(timeout=10)
                assert stopped.returncode != 0, (stopped.stdout, stopped.stderr)
                assert marker.read_text().strip() == str(process.pid)
                print("PASS reproduced supervisor replacement and herd EOF:",
                      stopped.stderr.strip(), flush=True)
            else:
                assert stopped.returncode == 0, (home, stopped.stdout, stopped.stderr)
                wait_for(marker.exists, process)
                assert process.pid not in [int(value) for value in marker.read_text().split()]
                assert process.poll() is None
                status = herd("status", "root")
                assert status.returncode == 0, (home, status.stdout, status.stderr)
                restarted = herd("start", "oci-probe")
                assert restarted.returncode == 0, (home, restarted.stdout, restarted.stderr)
                print(f"PASS {case}: pull/stop use children; supervisor survives and restarts", flush=True)
        finally:
            if process.poll() is None:
                process.terminate()
                try:
                    process.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    process.kill()
                    process.wait(timeout=5)
