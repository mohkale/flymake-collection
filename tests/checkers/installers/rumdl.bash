#!/usr/bin/env bash
set -euo pipefail

RUMDL_VERSION="0.4.4"
cd "$(mktemp -d)"

curl -fsSL "https://github.com/rvben/rumdl/releases/download/v${RUMDL_VERSION}/rumdl-v${RUMDL_VERSION}-x86_64-unknown-linux-musl.tar.gz" |
  tar -xzv
mv rumdl /usr/bin/

rm -rf "$(pwd)"
cd -
