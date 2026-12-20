#!/bin/sh
set -eu
export CDPATH=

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
  *) rove_home=./$rove_home ;;
esac

if [ -L "$rove_home" ] || [ ! -d "$rove_home" ]; then
  exit 0
fi
rove_home=$(cd "$rove_home" && pwd -P)
record=$rove_home/.rove-install
if [ -L "$record" ] || [ ! -f "$record" ]; then
  exit 0
fi
stage=$rove_home/.rove-installing
mkdir "$stage"
trap 'rmdir "$stage"' 0
trap 'exit 1' HUP INT TERM
{
  IFS= read -r installed_home &&
  IFS= read -r legacy_home_identity &&
  IFS= read -r bin_dir &&
  IFS= read -r legacy_link_identity &&
  IFS= read -r bin_inode
} < "$record" || exit 0
[ "$installed_home" = "$rove_home" ] || exit 0
case "$bin_dir" in
  /*) ;;
  *) exit 0 ;;
esac

command_path=$bin_dir/rove
if [ "$(cd "$bin_dir" 2>/dev/null && pwd -P)" = "$bin_dir" ]; then
  if [ -L "$command_path" ] &&
     [ "$(readlink "$command_path")" = "$rove_home/source/bin/rove" ]; then
    rm "$command_path"
  fi
  bin_inode=${bin_inode##*:}
  if [ -n "$bin_inode" ]; then
    listing=$(ls -di "$bin_dir")
    if [ "$bin_inode" = "${listing%% *}" ]; then
      rmdir "$bin_dir" 2>/dev/null || :
    fi
  fi
fi

case "$bin_dir/" in
  "$rove_home/source/"*)
    if [ ! -e "$command_path" ] && [ ! -L "$command_path" ]; then
      rm -rf "$rove_home/source"
    fi
    ;;
  *) rm -rf "$rove_home/source" ;;
esac
rm "$record"
rmdir "$stage"
trap - 0
rmdir "$rove_home" 2>/dev/null || :
printf 'Uninstalled %s\n' "$rove_home"
