# rigfit: re-fit the calling seat's tmux window (VID-863).
# Temporary until OpenRig stops pinning window-size; see rigfit.py.
# Imported into the Darwin home-manager config from README.org.
{ pkgs, ... }:

{
  home.packages = [
    (pkgs.writeShellScriptBin "rigfit" ''
      exec ${pkgs.python3}/bin/python3 ${./rigfit.py} "$@"
    '')
  ];
}
