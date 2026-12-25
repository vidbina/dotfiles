# Per-machine configuration. Copy or symlink to machines.nix.
# This is the single place to configure user and path settings.
[
  {
    name = "berlin26-m5pro";
    system = "aarch64-darwin";
    username = "vidbina";
    dotfilesPath = "/Users/vidbina/Code/vidbina/dotfiles";
    extraModules = [
      {
        networking.hostName = "berlin26-m5pro";
        ids.gids.nixbld = 350;
        system.stateVersion = 5;
      }
      # CI runner for vidbina/dotfiles (VID-855), see "Self-hosted GitHub
      # Actions runner" below.
      ./github-runner.nix
      # Keeps other local accounts away from OpenRig and Codex (VID-857), see
      # "Local account hardening" below.
      ./local-hardening.nix
    ];
  }
  {
    name = "tokyo23-m2";
    system = "aarch64-darwin";
    username = "vidbina";
    dotfilesPath = "/Users/vidbina/Code/vidbina/dotfiles";
    extraModules = [ ];
  }
]
