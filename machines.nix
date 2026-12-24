# Per-machine configuration. Copy or symlink to machines.nix.
# This is the single place to configure user and path settings.
let
  # Fill in dotfilesPath from the machine's username, unless it sets its own.
  machine =
    attrs@{ username, ... }:
    { dotfilesPath = "/Users/${username}/Code/vidbina/dotfiles"; } // attrs;
in
map machine [
  {
    name = "berlin26-m5pro";
    system = "aarch64-darwin";
    username = "vidbina";
    extraModules = [
      {
        networking.hostName = "berlin26-m5pro";
        ids.gids.nixbld = 350;
        system.stateVersion = 5;
      }
    ];
  }
  {
    name = "tokyo23-m2";
    system = "aarch64-darwin";
    username = "vidbina";
    extraModules = [ ];
  }
]
