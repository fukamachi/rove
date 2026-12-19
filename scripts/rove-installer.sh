#!/bin/sh
set -eu

VERSION=${VERSION:-heads/master}
archive=${ROVE_ARCHIVE:-https://github.com/fukamachi/rove/archive/refs/$VERSION.tar.gz}
rove_home=${ROVE_HOME:-${XDG_DATA_HOME:-"$HOME/.local/share"}/rove}

if ! command -v sbcl >/dev/null 2>&1; then
  echo "ERROR: sbcl is required to run rove." >&2
  exit 1
fi

mkdir -p -- "$(dirname "$rove_home")"
mkdir -- "$rove_home"
rove_home=$(cd "$rove_home" && pwd -P)
bin_dir=${ROVE_BIN_DIR:-${XDG_BIN_HOME:-"$rove_home/bin"}}
link_created=
bin_created=
cleanup() {
  if [ -n "$link_created" ]; then
    rm -- "$bin_dir/rove"
  fi
  if [ -n "$bin_created" ]; then
    rmdir -- "$bin_dir" 2>/dev/null || :
  fi
  rm -r -- "$rove_home"
}
trap cleanup EXIT
trap 'exit 1' HUP INT TERM

printf 'Downloading %s\n' "$archive"
curl -fsSL "$archive" -o "$rove_home/rove.tar.gz"
mkdir -- "$rove_home/source"
tar -xzf "$rove_home/rove.tar.gz" --strip-components=1 -C "$rove_home/source"
rm -- "$rove_home/rove.tar.gz"

if [ ! -d "$bin_dir" ]; then
  mkdir -p -- "$(dirname "$bin_dir")"
  mkdir -- "$bin_dir"
  bin_created=1
fi
bin_dir=$(cd "$bin_dir" && pwd -P)
ROVE_BIN_DIR=$bin_dir "$rove_home/source/scripts/install.sh"
link_created=1
home_identity=$(stat -c '%d:%i' -- "$rove_home")
link_identity=$(stat -c '%d:%i:%z' -- "$bin_dir/rove")
bin_identity=
if [ -n "$bin_created" ]; then
  bin_identity=$(stat -c '%d:%i' -- "$bin_dir")
fi
printf '%s\n' "$rove_home" "$home_identity" "$bin_dir" "$link_identity" "$bin_identity" \
  > "$rove_home/.rove-install.tmp"
mv -T -- "$rove_home/.rove-install.tmp" "$rove_home/.rove-install"
trap - EXIT
printf 'Add %s to PATH to run rove.\n' "$bin_dir"
