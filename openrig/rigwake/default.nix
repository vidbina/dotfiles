# rigwake: start the OpenRig daemon and restore the rigs rignap put to sleep
# (VID-752, VID-741, VID-857). See README.md here; the logic is rigwake.py.
# Imported into the Darwin home-manager config from README.org.
{ config, pkgs, lib, ... }:

let
  # The daemon's PATH: rig and tmux are in the user profile, herdr and claude
  # in Homebrew.
  cleanPath = lib.concatStringsSep ":" [
    "/etc/profiles/per-user/${config.home.username}/bin"
    "${config.home.homeDirectory}/.nix-profile/bin"
    "/run/current-system/sw/bin"
    "/nix/var/nix/profiles/default/bin"
    "/opt/homebrew/bin"
    "/usr/bin"
    "/bin"
    "/usr/sbin"
    "/sbin"
  ];
in
{
  home.packages = [
    (pkgs.writeShellApplication {
      name = "rigwake";
      text = ''
        exec ${pkgs.python3}/bin/python3 -I ${./rigwake.py} --path=${lib.escapeShellArg cleanPath} "$@"
      '';
    })
  ];
}
