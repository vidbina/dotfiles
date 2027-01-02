# security-unlock-path: the owner's show/accept command for the unlock-path
# baseline (VID-887). It runs unlock_path.py from the same store copy of this
# folder that the security-watch jobs run (`scripts = ./security` in
# security-watch.nix), so it always matches the switched system. exec keeps
# the terminal, so accept still refuses without one. Imported into the Darwin
# home-manager config from README.org.
{ pkgs, ... }:

{
  home.packages = [
    (pkgs.writeShellScriptBin "security-unlock-path" ''
      exec ${pkgs.python3}/bin/python3 ${./.}/unlock_path.py "$@"
    '')
  ];
}
