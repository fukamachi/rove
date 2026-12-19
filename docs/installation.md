# Installation

See the [README](../README.markdown#installation) for the installation commands.

## Standalone installation

The installer puts Rove under `${XDG_DATA_HOME:-$HOME/.local/share}/rove`
and prints the executable directory to add to `PATH`. Set `ROVE_HOME` to
change the installation directory.

On the first install, the installer chooses the executable directory in
this order.

1. `ROVE_BIN_DIR`
2. `XDG_BIN_HOME`
3. The installation's `bin/` directory

### Updates

Rerun the installer to update Rove. An update uses the existing executable
directory unless you set `ROVE_BIN_DIR` or `XDG_BIN_HOME`.

Set `ROVE_ARCHIVE` to download a different source archive. A failed update
leaves the installed command and source in place.

## Running from a checkout

To run from an existing checkout, use `bin/rove` directly or run
`scripts/install.sh` to link it into `ROVE_BIN_DIR`, `XDG_BIN_HOME`, or
`$HOME/.local/bin`, in that order. You can rerun the script from the same checkout.

Both installers report an error if a file, directory, or link to a
different target occupies the command path.

## Dependency loading

Run `rove t.asd` from your project directory. Rove loads the project's
`.qlot/setup.lisp` when present, otherwise it loads `$QUICKLISP_HOME/setup.lisp`
if you set `QUICKLISP_HOME`.

SBCL can run tests without downloaded dependencies when the test system
only needs Rove.

## Uninstalling

Use the uninstaller below to remove an archive installation.

```sh
curl -fsSL https://raw.githubusercontent.com/fukamachi/rove/master/scripts/rove-uninstaller.sh | sh
```

Use the same `ROVE_HOME` or `XDG_DATA_HOME` setting you used for installation.
Uninstall works even if you have already removed `source/`. It removes the
installation directory when empty, so files you add alongside `source/` stay
in place.
