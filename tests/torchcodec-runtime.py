# SPDX-License-Identifier: GPL-3.0-or-later
"""Run with the target profile's Python: tests/torchcodec-runtime.py FFMPEG DRIVER_LIB."""

import os
from pathlib import Path
import subprocess
import sys
import tempfile


if len(sys.argv) != 3:
    raise SystemExit(__doc__)
ffmpeg, driver_lib = (Path(value).resolve() for value in sys.argv[1:])
assert ffmpeg.is_file(), ffmpeg
assert (driver_lib / "libcuda.so.1").is_file(), driver_lib
if any(driver_lib.glob("libavcodec.so*")):
    raise SystemExit("Use a dedicated NVIDIA driver directory, not a profile/FFmpeg directory")

parent = Path(__file__).resolve().parent.parent / ".temp/torchcodec-runtime-tests"
parent.mkdir(parents=True, exist_ok=True)
home = Path(tempfile.mkdtemp(prefix="fixture-", dir=parent))
env = {
    "HOME": str(home),
    "LANG": "C",
    "PATH": str(ffmpeg.parent) + ":/run/current-system/profile/bin",
    "OMP_NUM_THREADS": "2",
    "OPENBLAS_NUM_THREADS": "2",
    "CUDA_CACHE_PATH": str(home / "cuda-cache"),
    "TORCH_HOME": str(home / "torch"),
    "LD_LIBRARY_PATH": str(driver_lib),
}
for kind in ("CONFIG", "CACHE", "DATA", "STATE", "RUNTIME"):
    directory = home / kind.lower()
    directory.mkdir(mode=0o700)
    env[f"XDG_{kind}_{'DIR' if kind == 'RUNTIME' else 'HOME'}"] = str(directory)
for name in ("cuda-cache", "torch"):
    (home / name).mkdir(mode=0o700)
for variable in ("GUIX_PYTHONPATH", "PYTHONPATH"):
    if variable in os.environ:
        env[variable] = os.environ[variable]

video = home / "fixture.mp4"
with (home / "encode.log").open("w") as log:
    subprocess.run(
        [str(ffmpeg), "-hide_banner", "-loglevel", "error", "-nostdin",
         "-threads", "2", "-filter_threads", "1", "-f", "lavfi", "-i",
         "testsrc2=size=640x360:rate=10", "-frames:v", "10", "-c:v",
         "libx264", "-preset", "ultrafast", "-pix_fmt", "yuv420p", str(video)],
        env=env, stdout=log, stderr=subprocess.STDOUT, check=True, timeout=60,
    )

# Keep FFmpeg directories out of LD_LIBRARY_PATH: its dependency must supply CUDA.
probe = """
import sys

# TorchVision imports PyAV when available, before TorchCodec loads FFmpeg.
import av
import torch
from torchcodec.decoders import VideoDecoder

assert torch.cuda.is_available()
torch.set_num_threads(2)
print("PyTorch", torch.__version__, "CUDA", torch.version.cuda, flush=True)
print("PyAV", av.__version__, "loaded before TorchCodec", flush=True)
for device in ("cpu", "cuda"):
    decoder = VideoDecoder(sys.argv[1], device=device, num_ffmpeg_threads=1)
    assert len(decoder) == 10, len(decoder)
    frames = decoder.get_frames_at([0, 5, 9]).data
    assert frames.device.type == device
    assert frames.shape == (3, 3, 360, 640), frames.shape
    assert frames.dtype == torch.uint8
    assert 5 < frames.float().mean().item() < 250
    assert not torch.equal(frames[0], frames[-1])
    print("PASS TorchCodec native video decode on", device, flush=True)
"""
print(f"Private TorchCodec fixture: {home}", flush=True)
subprocess.run([sys.executable, "-c", probe, str(video)], env=env,
               check=True, timeout=90)
