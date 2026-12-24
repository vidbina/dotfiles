# Per-machine configuration. Copy or symlink to machines.nix.
# This is the single place to configure per-machine user settings.
[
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
