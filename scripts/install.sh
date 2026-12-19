#!/bin/sh
set -eu

source_dir=$(CDPATH= cd "$(dirname "$0")/.." && pwd -P)
bin_dir=${ROVE_BIN_DIR:-${XDG_BIN_HOME:-"$HOME/.local/bin"}}
case "$bin_dir" in
  /*) ;;
  *) bin_dir=./$bin_dir ;;
esac

target=$source_dir/bin/rove
command_path=$bin_dir/rove
mkdir -p "$bin_dir"
if [ -L "$command_path" ] && [ "$(readlink "$command_path")" = "$target" ]; then
  :
elif [ -e "$command_path" ] || [ -L "$command_path" ]; then
  printf 'ERROR: %s already exists.\n' "$command_path" >&2
  exit 1
else
  ln -s "$target" "$bin_dir/"
fi
printf 'Installed %s\n' "$command_path"
