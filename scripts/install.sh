#!/bin/sh
set -eu

source_dir=$(cd "$(dirname "$0")/.." && pwd -P)
bin_dir=${ROVE_BIN_DIR:-${XDG_BIN_HOME:-"$HOME/.local/bin"}}

mkdir -p -- "$bin_dir"
ln -sT -- "$source_dir/bin/rove" "$bin_dir/rove"
printf 'Installed %s\n' "$bin_dir/rove"
