# Tangled from README.org
# Scheduled, read-only security checks (VID-859). See "Security watch".
{ pkgs, username, ... }:

let
  mscp = pkgs.callPackage ./security-watch/mscp.nix { };
  home = "/Users/${username}";
  logs = "${home}/Library/Logs/security-watch.log";
  # vulnxscan shells out to nix-store; the rest use absolute paths.
  path = "/run/current-system/sw/bin:/nix/var/nix/profiles/default/bin:/usr/bin:/bin:/usr/sbin:/sbin";
  env = {
    PATH = path;
    SECURITY_WATCH_NOTIFY = "${./security-watch/notify.sh}";
    RIG = "/etc/profiles/per-user/${username}/bin/rig";
    JQ = "${pkgs.jq}/bin/jq";
  };
  userJob = script: when: extraEnv: {
    serviceConfig = {
      ProgramArguments = [ "/bin/bash" "${script}" ];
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
    userJob ./security-watch/daily.sh { Hour = 10; Minute = 0; } { };

  launchd.user.agents.security-watch-weekly =
    userJob ./security-watch/weekly.sh { Weekday = 1; Hour = 11; Minute = 0; } {
      VULNXSCAN = "${pkgs.sbomnix}/bin/vulnxscan";
      OSV_SCANNER = "${pkgs.osv-scanner}/bin/osv-scanner";
    };

  launchd.user.agents.security-watch-knockknock =
    userJob ./security-watch/knockknock-monthly.sh { Day = 1; Hour = 12; Minute = 0; } { };

  # Root, because the compliance checks read system state the owner can't.
  # --check only; the wrapper refuses arguments.
  launchd.daemons.security-watch-mscp.serviceConfig = {
    ProgramArguments = [ "/bin/bash" "${./security-watch/mscp-monthly.sh}" ];
    EnvironmentVariables = {
      PATH = path;
      MSCP_COMPLIANCE = "${mscp}/bin/cis_lvl1_compliance.sh";
    };
    StartCalendarInterval = [ { Day = 1; Hour = 9; Minute = 30; } ];
    StandardOutPath = "/var/log/security-watch-mscp.log";
    StandardErrorPath = "/var/log/security-watch-mscp.log";
  };
}
