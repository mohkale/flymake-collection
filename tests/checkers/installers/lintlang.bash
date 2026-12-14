#!/usr/bin/env bash
set -eu

# The Ubuntu 20.04 test image uses Python 3.8. LintLang requires Python 3.10+.
python3.8 -m pip install uv==0.10.9
UV_TOOL_DIR=/opt/lintlang-tools UV_TOOL_BIN_DIR=/usr/local/bin \
  uv tool install --managed-python --python 3.12 lintlang==0.10.0
