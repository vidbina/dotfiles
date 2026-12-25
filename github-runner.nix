# Tangled from README.org
# Self-hosted GitHub Actions runner for vidbina/dotfiles CI (VID-855).
# The default for validate while the repo variable LOCAL_RUNNER is "on"; the
# run-hosted PR label falls back to hosted macOS. Fork-PR approval for all
# outside contributors is a precondition (README.org, "Owner steps").
{ ... }:

{
  services.github-runners.dotfiles = {
    enable = true;
    url = "https://github.com/vidbina/dotfiles";
    extraLabels = [ "self-hosted-macos" ];

    # Written by the owner only, outside every checkout. Never committed, and
    # never read by an agent seat. A string, so it is not copied to the store.
    tokenFile = "/var/lib/github-runners/dotfiles.token";

    # null for both: nix-darwin creates and manages the dedicated
    # _github-runner user and group, so jobs never run as the owner.
    user = null;
    group = null;
  };
}
