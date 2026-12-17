#!/bin/zsh
set -eu
cd "${0:A:h}"
exec python3 -m jupyterlab Commander4-Playground.ipynb --ServerApp.root_dir="$PWD" --ServerApp.ip=127.0.0.1
