#!/bin/sh
set -eu

rove_home=${ROVE_HOME:-${XDG_DATA_HOME:-"$HOME/.local/share"}/rove}

if [ -L "$rove_home" ] || [ ! -d "$rove_home" ]; then
  exit 0
fi
rove_home=$(cd "$rove_home" && pwd -P)
record=$rove_home/.rove-install
if [ -L "$record" ] || [ ! -f "$record" ]; then
  exit 0
fi
{
  IFS= read -r installed_home
  IFS= read -r home_identity
  IFS= read -r bin_dir
  IFS= read -r link_identity
  IFS= read -r bin_identity
} < "$record"
[ "$installed_home" = "$rove_home" ] &&
  [ "$home_identity" = "$(stat -c '%d:%i' -- "$rove_home")" ] || exit 0
case "$bin_dir" in
  /*) ;;
  *) exit 0 ;;
esac

command_path=$bin_dir/rove
if [ -L "$command_path" ] &&
   [ "$(readlink "$command_path")" = "$rove_home/source/bin/rove" ] &&
   [ "$link_identity" = "$(stat -c '%d:%i:%z' -- "$command_path")" ]; then
  rm -- "$command_path"
fi
if [ -n "$bin_identity" ] && [ ! -L "$bin_dir" ] && [ -d "$bin_dir" ] &&
   [ "$bin_identity" = "$(stat -c '%d:%i' -- "$bin_dir")" ]; then
  rmdir -- "$bin_dir" 2>/dev/null || :
fi
case "$bin_dir/" in
  "$rove_home/source/"*)
    if [ ! -e "$command_path" ] && [ ! -L "$command_path" ]; then
      rm -r -- "$rove_home/source"
    fi
    ;;
  *) rm -r -- "$rove_home/source" ;;
esac
rm -- "$record"
rmdir -- "$rove_home" 2>/dev/null || :
printf 'Uninstalled %s\n' "$rove_home"
