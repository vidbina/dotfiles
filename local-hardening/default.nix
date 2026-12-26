# Keeps other local accounts away from OpenRig and Codex (VID-857): pf on the
# daemon port, Codex Computer Use off, the CUAService socket folder at 700,
# and a watch on the SecurityAgent plugin folder. See README.md here.
{ config, pkgs, ... }:

let
  owner = config.system.primaryUser;

  pfAnchor = "com.apple/dotfiles-openrig";
  pfRulesFile = "/etc/pf.anchors/dotfiles-openrig";

  # python3 by its store path (-I: no PYTHON* variables, no script dir or cwd
  # on sys.path), running a store copy of the script: root-owned, read-only.
  python = "${pkgs.python3}/bin/python3";
in
{
  # Only the owner connects to the OpenRig daemon on loopback. The main
  # /etc/pf.conf evaluates every anchor under com.apple/*.
  environment.etc."pf.anchors/dotfiles-openrig".source = ./pf-openrig.conf;

  launchd.daemons.pf-dotfiles-openrig = {
    script = ''
      /sbin/pfctl -a ${pfAnchor} -f ${pfRulesFile}
      /sbin/pfctl -E
    '';
    serviceConfig = {
      RunAtLoad = true;
      WatchPaths = [ pfRulesFile ];
      StandardErrorPath = "/var/log/pf-dotfiles-openrig.log";
      StandardOutPath = "/var/log/pf-dotfiles-openrig.log";
    };
  };

  # Codex Computer Use off and locked use not allowed, from the system
  # requirements file (lowest precedence: cloud admin and MDM rank above it).
  environment.etc."codex/requirements.toml".text = ''
    [features]
    computer_use = false

    [computer_use]
    allow_locked_computer_use = false
  '';

  # chmod 700 on the CUAService folder at login and whenever /private/tmp or
  # the folder changes. Never connects to the socket.
  launchd.user.agents.lock-cuaservice-dir.serviceConfig = {
    ProgramArguments = [ python "-I" "${./lock_cuaservice_dir.py}" ];
    RunAtLoad = true;
    WatchPaths = [ "/private/tmp" "/private/tmp/com.openai.sky.CUAService" ];
  };

  # One queue row to operator-agent@kernel per new SecurityAgent plugin.
  launchd.user.agents.watch-security-plugins.serviceConfig = {
    ProgramArguments = [
      python
      "-I"
      "${./watch_security_plugins.py}"
      "--rig=/etc/profiles/per-user/${owner}/bin/rig"
    ];
    RunAtLoad = true;
    WatchPaths = [ "/Library/Security/SecurityAgentPlugins" ];
  };
}
