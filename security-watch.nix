# Tangled from README.org
# Scheduled, read-only security checks (VID-859). See "Security watch"; the
# scripts, their tests and the mSCP build live in security/.
{ lib, pkgs, username, ... }:

let
  mscp = pkgs.callPackage ./security/mscp.nix { };
  # The whole folder, so each script can import common.py beside it.
  scripts = ./security;
  python = "${pkgs.python3}/bin/python3";
  home = "/Users/${username}";
  # Both Skydive copies (VID-858): blocked at every switch, checked daily.
  skydiveBins = [
    "${home}/.codex/skydive/Skydive.app/Contents/MacOS/Skydive"
    "/Applications/ChatGPT.app/Contents/Resources/Skydive.app/Contents/MacOS/Skydive"
  ];
  # SkydiveHelper is signed com.openai.sky.dive.agent, not com.openai.sky.dive,
  # so the firewall gives it an entry of its own (VID-887). It is a separate
  # group: a helper must never count as blocked through Skydive's entry.
  skydiveHelperBins = map
    (skydive: "${lib.removeSuffix "/MacOS/Skydive" skydive}/SharedSupport/SkydiveHelper.app/Contents/MacOS/SkydiveHelper")
    skydiveBins;
  # Claude Code's cask binary (VID-888): released from quarantine at every
  # switch once its signature checks out. See "Claude Code" in README.org.
  claudeCaskroom = "/opt/homebrew/Caskroom/claude-code@latest";
  logs = "${home}/Library/Logs/security-watch.log";
  # vulnxscan shells out to nix-store; the rest use absolute paths.
  path = "/run/current-system/sw/bin:/nix/var/nix/profiles/default/bin:/usr/bin:/bin:/usr/sbin:/sbin";
  env = {
    PATH = path;
    RIG = "/etc/profiles/per-user/${username}/bin/rig";
  };
  userJob = script: when: extraEnv: {
    serviceConfig = {
      ProgramArguments = [ python "${scripts}/${script}" ];
      EnvironmentVariables = env // extraEnv;
      StartCalendarInterval = [ when ];
      ProcessType = "Background";
      StandardOutPath = logs;
      StandardErrorPath = logs;
    };
  };
in
{
  launchd.user.agents.security-watch-daily =
    userJob "daily.py" { Hour = 10; Minute = 0; } {
      SKYDIVE_BINS = lib.concatStringsSep ":" skydiveBins;
      SKYDIVE_HELPER_BINS = lib.concatStringsSep ":" skydiveHelperBins;
    };

  # nix-darwin's firewall options have no per-app block, so activation blocks
  # incoming connections for each Skydive copy that exists, then for each
  # SkydiveHelper copy: one run per signature, since copies share one firewall
  # entry only within a signature (VID-887). Already blocked or missing copies
  # are left alone, and nothing here can fail the switch. Both run after the
  # Homebrew step, so a ChatGPT reinstall in the same switch is covered.
  # postActivation runs after the Homebrew step, so the claude binary it
  # checks is the one this switch installed (VID-888); it can't fail the
  # switch either.
  system.activationScripts.postActivation.text = lib.mkAfter ''
    echo "blocking incoming connections for Skydive..." >&2
    ${python} ${scripts}/skydive_block.py ${lib.escapeShellArgs skydiveBins} || true
    ${python} ${scripts}/skydive_block.py ${lib.escapeShellArgs skydiveHelperBins} || true
    echo "releasing Claude Code's cask binary from quarantine, if Anthropic signed it..." >&2
    ${python} ${scripts}/claude_quarantine.py ${lib.escapeShellArgs [ claudeCaskroom username ]} || true
  '';

  # Root, so the list includes every account's listeners (root daemons,
  # _github-runner), not just the owner's. Only lsof runs as root; the file it
  # writes is world-readable and read by the owner's daily job. It also runs
  # at load, so the file exists right after a switch.
  launchd.daemons.security-watch-listeners.serviceConfig = {
    ProgramArguments = [
      python
      "${scripts}/listeners.py"
      "/Library/Logs/security-watch/listeners.txt"
    ];
    EnvironmentVariables.PATH = path;
    StartCalendarInterval = [ { Hour = 9; Minute = 45; } ];
    RunAtLoad = true;
    StandardOutPath = "/var/log/security-watch-listeners.log";
    StandardErrorPath = "/var/log/security-watch-listeners.log";
  };

  launchd.user.agents.security-watch-weekly =
    userJob "weekly.py" { Weekday = 1; Hour = 11; Minute = 0; } {
      VULNXSCAN = "${pkgs.sbomnix}/bin/vulnxscan";
      OSV_SCANNER = "${pkgs.osv-scanner}/bin/osv-scanner";
    };

  # KnockKnock itself is this job's executable, so Full Disk Access granted to
  # /Applications/KnockKnock.app applies. macOS charges the access to the
  # job's executable, and a nix python changes identity with every rebuild
  # (its code requirement is a bare cdhash); KnockKnock's is its Developer ID
  # team, which survives updates. The python job below only reads the output.
  launchd.user.agents.security-watch-knockknock-export.serviceConfig = {
    ProgramArguments = [ "/Applications/KnockKnock.app/Contents/MacOS/KnockKnock" "-whosthere" "-skipVT" ];
    StartCalendarInterval = [ { Day = 1; Hour = 11; Minute = 50; } ];
    ProcessType = "Background";
    StandardOutPath = "${home}/.local/state/security-watch/knockknock-export.json";
    StandardErrorPath = logs;
  };

  # Waits up to ten minutes for a fresh export: after sleep, launchd starts
  # both missed jobs at once on wake.
  launchd.user.agents.security-watch-knockknock =
    userJob "knockknock_monthly.py" { Day = 1; Hour = 12; Minute = 0; } { };

  # Root, because the compliance checks read system state the owner can't.
  # --check only; the wrapper refuses arguments.
  launchd.daemons.security-watch-mscp.serviceConfig = {
    ProgramArguments = [ python "${scripts}/mscp_monthly.py" ];
    EnvironmentVariables = {
      PATH = path;
      MSCP_COMPLIANCE = "${mscp}/bin/cis_lvl1_compliance.sh";
    };
    StartCalendarInterval = [ { Day = 1; Hour = 9; Minute = 30; } ];
    StandardOutPath = "/var/log/security-watch-mscp.log";
    StandardErrorPath = "/var/log/security-watch-mscp.log";
  };
}
