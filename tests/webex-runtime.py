# SPDX-License-Identifier: GPL-3.0-or-later
"""Run: python3 tests/webex-runtime.py OUTPUT XVFB XWININFO [IMPORT]."""

import os
from pathlib import Path
import re
import select
import shutil
import signal
import subprocess
import sys
import tempfile
import time


if len(sys.argv) not in (4, 5):
    raise SystemExit(__doc__)
output, xvfb, xwininfo = (Path(value).resolve() for value in sys.argv[1:4])
parent = Path(__file__).resolve().parent.parent / ".temp/webex-runtime-tests"
parent.mkdir(parents=True, exist_ok=True)
home = Path(tempfile.mkdtemp(prefix="fixture-", dir=parent))
env = {"HOME": str(home), "LANG": "en_US.utf8",
       "PATH": "/run/current-system/profile/bin",
       "XDG_DATA_DIRS": "/run/current-system/profile/share"}
for kind in ("CONFIG", "CACHE", "DATA", "STATE", "RUNTIME"):
    directory = home / kind.lower()
    directory.mkdir(mode=0o700)
    env[f"XDG_{kind}_{'DIR' if kind == 'RUNTIME' else 'HOME'}"] = str(directory)

dispatcher = output / "lib/Webex/lib/libGLX.so.0"
assert dispatcher.is_file() and not dispatcher.is_symlink()
rpath = subprocess.check_output(
    [shutil.which("patchelf"), "--print-rpath", str(dispatcher)], env=env, text=True
).strip().split(":")
assert "/run/current-system/profile/lib" in rpath
assert any(path.startswith("/gnu/store/") and
           (Path(path) / "libGLX_mesa.so.0").is_file() for path in rpath)
assert "LD_LIBRARY_PATH" not in env
print(f"Private Webex fixture: {home}", flush=True)


def line_from(process, description):
    if not select.select([process.stdout], [], [], 15)[0]:
        raise RuntimeError(f"{description} startup timed out")
    return process.stdout.readline().strip()


def stop(process):
    if process is None:
        return
    # Webex's launcher exits successfully before its GUI child does.
    try:
        os.killpg(process.pid, signal.SIGTERM)
    except ProcessLookupError:
        pass
    try:
        process.wait(timeout=10)
    except subprocess.TimeoutExpired:
        os.killpg(process.pid, signal.SIGKILL)
        process.wait()


server = bus = app = None
with (home / "startup.log").open("w") as log:
    try:
        server = subprocess.Popen(
            [str(xvfb), "-displayfd", "1", "-screen", "0", "1440x900x24", "-nolisten", "tcp"],
            env=env, stdout=subprocess.PIPE, stderr=log, text=True, start_new_session=True,
        )
        display = line_from(server, "Xvfb")
        assert display.isdigit(), display
        env["DISPLAY"] = ":" + display
        bus = subprocess.Popen(
            [shutil.which("dbus-daemon"), "--session", "--nofork", "--print-address=1"],
            env=env, stdout=subprocess.PIPE, stderr=log, text=True, start_new_session=True,
        )
        address = line_from(bus, "Private D-Bus")
        assert address.startswith("unix:"), address
        env["DBUS_SESSION_BUS_ADDRESS"] = address
        app = subprocess.Popen([str(output / "bin/webex")], env=env,
                               stdout=log, stderr=log, start_new_session=True)
        time.sleep(60)
        assert app.poll() in (None, 0), app.returncode
        windows = subprocess.check_output([str(xwininfo), "-root", "-tree"], env=env, text=True)
        (home / "windows.log").write_text(windows)
        main_windows = []
        for line in windows.splitlines():
            dimensions = re.search(r"\b(\d+)x(\d+)[+-]\d+[+-]\d+", line)
            if '"Webex"' in line and dimensions:
                width, height = (int(value) for value in dimensions.groups())
                if width >= 200 and height >= 100:
                    main_windows.append(line.strip())
        assert main_windows, windows
        if len(sys.argv) == 5:
            screenshot = home / "webex.png"
            subprocess.run([str(Path(sys.argv[4]).resolve()), "-window", "root", str(screenshot)],
                           env=env, check=True, timeout=30)
            print(f"Screenshot: {screenshot}", flush=True)
        print("PASS Webex main window after 60s without inherited library paths", flush=True)
        print("\n".join(main_windows), flush=True)
    finally:
        stop(app)
        stop(bus)
        stop(server)
