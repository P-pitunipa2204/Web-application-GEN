#!/usr/bin/env bash
# Install the earshot command (making and listening) with uv, at the commit these skills were copied from.
# --no-sources takes torch from PyPI instead of download.pytorch.org.
set -euo pipefail
command -v uv >/dev/null || pip install uv
uv tool install --force --no-sources \
  "earshot[mcp,listen] @ git+https://github.com/Leonxlnx/earshot@613c86743cc912c1dbbbf7a8c54ac472184b5b05"
earshot --help >/dev/null && echo "earshot is ready"
