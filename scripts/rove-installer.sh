#!/bin/sh
set -eu
export CDPATH=

VERSION=${VERSION:-heads/master}
archive=${ROVE_ARCHIVE:-https://github.com/fukamachi/rove/archive/refs/$VERSION.tar.gz}
rove_home=${ROVE_HOME:-${XDG_DATA_HOME:-"$HOME/.local/share"}/rove}
while [ "$rove_home" != / ]; do
  case "$rove_home" in
    */) rove_home=${rove_home%/} ;;
    */.) rove_home=${rove_home%.} ;;
    *) break ;;
  esac
done
case "$rove_home" in
  /*) ;;
  *) rove_home=$PWD/$rove_home ;;
esac

fail() {
  printf 'ERROR: %s\n' "$1" >&2
  exit 1
}

physical_directory() (
  cd "$1" && pwd -P
)

owned_link() {
  [ -L "$1" ] && [ "$(readlink "$1")" = "$target" ]
}

inode() {
  listing=$(ls -di "$1") || return
  printf '%s\n' "${listing%% *}"
}

check_command_path() {
  if [ -e "$1" ] || [ -L "$1" ]; then
    owned_link "$1" || fail "$1 already exists."
  fi
}

command -v sbcl >/dev/null 2>&1 || fail "sbcl is required to run rove."

home_created=
if [ -L "$rove_home" ]; then
  fail "$rove_home is a symbolic link."
elif [ ! -d "$rove_home" ]; then
  mkdir -p "$(dirname "$rove_home")"
  mkdir "$rove_home"
  home_created=1
fi
rove_home=$(physical_directory "$rove_home")
source_dir=$rove_home/source
target=$source_dir/bin/rove
record=$rove_home/.rove-install
stage=$rove_home/.rove-installing
old_bin=
old_bin_inode=
bin_dir=
bin_parent=
new_bin_path=
link_created=
download_pid=
publishing_source=
committed=

cleanup() {
  if [ -n "$download_pid" ]; then
    kill "$download_pid" 2>/dev/null || :
    wait "$download_pid" 2>/dev/null || :
  fi
  if [ -z "$committed" ]; then
    if [ -n "$link_created" ] && owned_link "$bin_dir/rove"; then
      rm "$bin_dir/rove"
    fi
    if [ -n "$bin_parent" ]; then
      directory=$new_bin_path
      while [ "$directory" != "$bin_parent" ]; do
        rmdir "$directory" 2>/dev/null || break
        directory=$(dirname "$directory")
      done
    fi
    if [ -n "$publishing_source" ] && [ ! -d "$stage/source" ]; then
      rm -r "$source_dir"
    fi
    if [ -e "$stage/old-source" ] || [ -L "$stage/old-source" ]; then
      mv "$stage/old-source" "$source_dir"
    fi
    if [ -L "$stage/old-link" ]; then
      mv "$stage/old-link" "$old_bin/rove"
    fi
  fi
  rm -r "$stage"
  if [ -z "$committed" ] && [ -n "$home_created" ]; then
    rmdir "$rove_home" 2>/dev/null || :
  fi
}

if [ -z "$home_created" ]; then
  [ ! -L "$record" ] && [ -f "$record" ] ||
    fail "$rove_home has no installation record."
fi
mkdir "$stage"
trap cleanup 0
trap 'exit 1' HUP INT TERM

if [ -z "$home_created" ]; then
  {
    IFS= read -r installed_home &&
    IFS= read -r legacy_home_identity &&
    IFS= read -r old_bin &&
    IFS= read -r legacy_link_identity &&
    IFS= read -r old_bin_inode
  } < "$record" || fail "$record is incomplete."
  [ "$installed_home" = "$rove_home" ] || fail "$record names a different installation."
  case "$old_bin" in
    /*) ;;
    *) fail "$record contains an invalid command directory." ;;
  esac
  old_bin_inode=${old_bin_inode##*:}
fi

bin_dir=${ROVE_BIN_DIR:-${XDG_BIN_HOME:-${old_bin:-"$rove_home/bin"}}}
case "$bin_dir" in
  /*) ;;
  *) bin_dir=$PWD/$bin_dir ;;
esac
bin_path() (
  directory=$1
  suffix=
  while [ ! -d "$directory" ]; do
    suffix=/$(basename "$directory")$suffix
    directory=$(dirname "$directory")
  done
  parent=$(physical_directory "$directory") || exit
  if [ -n "$suffix" ]; then
    printf '%s%s\n' "${parent%/}" "$suffix"
  else
    printf '%s\n' "$parent"
  fi
)
bin_dir=$(bin_path "$bin_dir")
case "$bin_dir/" in
  "$stage/"*) fail "$bin_dir is reserved for the installer." ;;
esac
check_command_path "$bin_dir/rove"

printf 'Downloading %s\n' "$archive"
curl -fsSL "$archive" -o "$stage/rove.tar.gz" &
download_pid=$!
wait "$download_pid"
download_pid=
mkdir "$stage/source"
tar -xzf "$stage/rove.tar.gz" --strip-components=1 -C "$stage/source"
[ -f "$stage/source/bin/rove" ] && [ -x "$stage/source/bin/rove" ] ||
  fail "The archive has no executable bin/rove."
check_command_path "$bin_dir/rove"
case "$old_bin/" in
  "$source_dir/"*) check_command_path "$old_bin/rove" ;;
esac

trap '' HUP INT TERM
if [ -e "$source_dir" ] || [ -L "$source_dir" ]; then
  mv "$source_dir" "$stage/old-source"
fi
publishing_source=1
mv "$stage/source" "$source_dir"

if [ ! -d "$bin_dir" ]; then
  bin_parent=$(dirname "$bin_dir")
  while [ ! -d "$bin_parent" ]; do
    bin_parent=$(dirname "$bin_parent")
  done
  new_bin_path=$bin_dir
  mkdir -p "$bin_dir"
fi
bin_dir=$(physical_directory "$bin_dir")
command_path=$bin_dir/rove
check_command_path "$command_path"
if ! owned_link "$command_path"; then
  ln -s "$target" "$bin_dir/"
  link_created=1
fi

bin_inode=
if [ -n "$bin_parent" ]; then
  bin_inode=$(inode "$bin_dir")
elif [ "$bin_dir" = "$old_bin" ] && [ -n "$old_bin_inode" ] &&
     [ "$old_bin_inode" = "$(inode "$bin_dir")" ]; then
  bin_inode=$old_bin_inode
fi
printf '%s\n' "$rove_home" '' "$bin_dir" '' "$bin_inode" > "$stage/record"
if [ -n "$old_bin" ] && [ "$old_bin" != "$bin_dir" ] &&
   [ "$(physical_directory "$old_bin" 2>/dev/null)" = "$old_bin" ] &&
   owned_link "$old_bin/rove"; then
  mv "$old_bin/rove" "$stage/old-link"
fi

mv "$stage/record" "$record"
committed=1
if [ -n "$old_bin_inode" ] && [ "$old_bin" != "$bin_dir" ] &&
   [ "$(physical_directory "$old_bin" 2>/dev/null)" = "$old_bin" ] &&
   [ "$old_bin_inode" = "$(inode "$old_bin")" ]; then
  rmdir "$old_bin" 2>/dev/null || :
fi
printf 'Add %s to PATH to run rove.\n' "$bin_dir"
