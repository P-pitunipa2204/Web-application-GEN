#!/usr/bin/env bash
# Install the voxcpm command with uv. Versions follow upstream's uv.lock: newer torch
# releases have no torch.jit.script, which voxcpm needs. Installed from GitHub because
# the PyPI release 2.0.3 lacks --seed.
set -euo pipefail
command -v uv >/dev/null || pip install uv
uv tool install --force --python 3.12 "voxcpm @ git+https://github.com/OpenBMB/VoxCPM@300e4260b509066151d623dc9c0aa922cf82232b" \
  --with torch==2.10.0 --with torchaudio==2.10.0 \
  --with torchcodec==0.10.0 --with transformers==5.3.0
voxcpm --help >/dev/null && echo "voxcpm is ready"
