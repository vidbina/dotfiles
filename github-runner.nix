# Tangled from README.org
# Self-hosted GitHub Actions runner for vidbina/dotfiles CI (VID-855).
# Runs validate for pushes to this repo while the repo variable LOCAL_RUNNER is
# "on"; pull_request runs stay on hosted macOS. Only the owner's own pushes get
# past the pre-job hook, every job needs the owner's Touch ID on the Mac, and a
# pf rule keeps jobs off loopback. Fork-PR approval for all outside
# contributors is a precondition (README.org, "Owner steps").
{ config, pkgs, lib, username, ... }:

let
  # The file sandbox around the runner service, and the jobs' own temp dir.
  sandboxProfile = ./github-runner/sandbox.sb;
  runnerTmp = "/private/var/lib/github-runners/tmp";
  runnerService = "github-runner-dotfiles";

  approvalBroker = pkgs.callPackage ./github-runner/approval-broker.nix { };
  approvalDir = "/private/var/lib/github-runner-approval";
  approvalSocket = "${approvalDir}/broker.sock";

  # The owner's public key, pinned here so that changing it takes a merged PR
  # and a switch. Until the file exists, the hook refuses every job.
  approvalKeyFile = ./github-runner/approval-key.pem;
  approvalKey =
    if builtins.pathExists approvalKeyFile then "${approvalKeyFile}" else "";

  # Store copies: root-owned and read-only, so a job can't edit them. The
  # runner only runs hook files whose names end in .sh. The pre-job wrapper
  # fixes the approval tooling and the wait, so a job can't redirect them.
  jobStartedScript = pkgs.writeText "github-runner-job-started-body.sh"
    (builtins.readFile ./github-runner/job-started.sh);
  jobStarted = pkgs.writeScript "github-runner-job-started.sh" ''
    #!${pkgs.bash}/bin/bash
    export APPROVAL_CLIENT=${lib.getExe approvalBroker}
    export APPROVAL_SOCKET=${approvalSocket}
    export APPROVAL_PUBKEY=${lib.escapeShellArg approvalKey}
    export APPROVAL_WAIT=300
    export OPENSSL=${pkgs.openssl}/bin/openssl
    export TIMEOUT=${pkgs.coreutils}/bin/timeout
    export JQ=${pkgs.jq}/bin/jq
    exec ${pkgs.bash}/bin/bash -e ${jobStartedScript}
  '';
  jobCompleted = pkgs.writeScript "github-runner-job-completed.sh"
    (builtins.readFile ./github-runner/job-completed.sh);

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
      # /private/tmp is off limits inside the sandbox.
      TMPDIR = runnerTmp;
    };
  };

  # Start the runner service inside the file sandbox: no /Users, no
  # /private/tmp, and explicitly no CUAService socket (VID-857). Children
  # (hooks, jobs) inherit it. This replaces the module's ProgramArguments with
  # the same command, wrapped.
  launchd.daemons.${runnerService}.serviceConfig.ProgramArguments = lib.mkForce [
    "/bin/sh"
    "-c"
    (lib.concatStringsSep " " [
      "/bin/wait4path /nix/store &&"
      "exec /usr/bin/sandbox-exec -f ${sandboxProfile}"
      "-D HOME_ROOT=/Users"
      "-D TMP_ROOT=/private/tmp"
      "-D CUA_DIR=/private/tmp/com.openai.sky.CUAService"
      "${config.launchd.daemons.${runnerService}.command}"
    ])
  ];

  # The same profile at a fixed path, for the owner's proofs.
  environment.etc."github-runner/sandbox.sb".source = sandboxProfile;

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

  # The Touch ID broker, in the owner's login session only (it needs the GUI
  # session for the prompt and the Secure Enclave key).
  launchd.user.agents.github-runner-approval = {
    serviceConfig = {
      ProgramArguments = [ (lib.getExe approvalBroker) "serve" approvalSocket ];
      LimitLoadToSessionType = "Aqua";
      RunAtLoad = true;
      KeepAlive = true;
      ProcessType = "Interactive";
      StandardOutPath = "/Users/${username}/Library/Logs/github-runner-approval.log";
      StandardErrorPath = "/Users/${username}/Library/Logs/github-runner-approval.log";
    };
  };

  # The socket's directory: the owner's, group _github-runner, so only those
  # two can reach the broker. The socket inherits the group.
  system.activationScripts.postActivation.text = lib.mkAfter ''
    mkdir -p ${approvalDir}
    chown ${username}:_github-runner ${approvalDir}
    chmod 0750 ${approvalDir}

    mkdir -p ${runnerTmp}
    chown _github-runner:_github-runner ${runnerTmp}
    chmod 0700 ${runnerTmp}
  '';

  # `github-runner-approval-broker init` creates the key; see the owner steps.
  environment.systemPackages = [ approvalBroker ];
}
