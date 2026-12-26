# Self-hosted GitHub Actions runner for vidbina/dotfiles CI (VID-855).
# See README.md in this folder. Runs validate for pushes to this repo while
# the repo variable LOCAL_RUNNER is "on"; pull_request runs stay on hosted
# macOS. Only the owner's own pushes get past the pre-job hook, and a pf rule
# keeps jobs off loopback. Fork-PR approval for all outside contributors is a
# precondition (README.md, "Owner steps").
{ pkgs, ... }:

let
  # The runner only runs hook files whose names end in .sh, and runs them
  # with bash. Each wrapper is one line that calls python3 by its store path
  # (-I: no PYTHON* variables, no script dir or cwd on sys.path), so a job
  # can't shadow the interpreter or the module. Store copies are root-owned
  # and read-only, so a job can't edit them either.
  python = "${pkgs.python3}/bin/python3";
  hook = name: script: pkgs.writeScript "github-runner-${name}.sh" ''
    exec ${python} -I ${script}
  '';
  jobStarted = hook "job-started" ./job_started.py;
  jobCompleted = hook "job-completed" ./job_completed.py;

  pfAnchor = "com.apple/dotfiles-github-runner";
  pfRulesFile = "/etc/pf.anchors/dotfiles-github-runner";
in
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

    # The pre-job hook refuses everything but the owner's pushes; a non-zero
    # exit stops the job before any step runs. The post-job hook empties the
    # job's workspace and temp directory.
    extraEnvironment = {
      ACTIONS_RUNNER_HOOK_JOB_STARTED = "${jobStarted}";
      ACTIONS_RUNNER_HOOK_JOB_COMPLETED = "${jobCompleted}";
    };
  };

  # Block every TCP/UDP connection the runner user makes on loopback, where
  # the OpenRig daemon and other local services listen without tokens for
  # local callers. The main /etc/pf.conf evaluates every anchor under
  # com.apple/*, so this anchor needs no change to it. pf does not cover unix
  # sockets or file reads.
  environment.etc."pf.anchors/dotfiles-github-runner".text = ''
    block drop out quick on lo0 proto { tcp udp } all user _github-runner
  '';

  # Load the anchor and take a pf enable reference at boot and whenever the
  # rules file changes. macOS loads /etc/pf.conf at boot but leaves pf off
  # until something enables it (pfctl -E).
  launchd.daemons.pf-github-runner = {
    script = ''
      /sbin/pfctl -a ${pfAnchor} -f ${pfRulesFile}
      /sbin/pfctl -E
    '';
    serviceConfig = {
      RunAtLoad = true;
      WatchPaths = [ pfRulesFile ];
      StandardErrorPath = "/var/log/pf-github-runner.log";
      StandardOutPath = "/var/log/pf-github-runner.log";
    };
  };
}
