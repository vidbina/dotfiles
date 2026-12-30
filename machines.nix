# Per-machine configuration. Copy or symlink to machines.nix.
# This is the single place to configure per-machine user settings.
[
  {
    name = "berlin26";
    system = "aarch64-darwin";
    username = "vidbina";
    extraModules = [
      {
        networking.hostName = "berlin26";
        # hostName also sets LocalHostName, but not ComputerName, the name
        # AirDrop and Sharing show; it defaults to null and is left as is.
        networking.computerName = "berlin26";
        ids.gids.nixbld = 350;
        system.stateVersion = 5;
      }
      # CI runner for vidbina/dotfiles (VID-855), see "Self-hosted GitHub
      # Actions runner" below.
      ./github-runner.nix
      # Scheduled security checks (VID-859), see "Security watch" below.
      ./security-watch.nix
    ];
  }
]
