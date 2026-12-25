# Tangled from README.org
# Keeps other local accounts away from OpenRig and Codex (VID-857): pf on the
# daemon port, Codex Computer Use off, the CUAService socket folder at 700,
# and a watch on the SecurityAgent plugin folder.
{ config, pkgs, ... }:

let
  owner = config.system.primaryUser;

  pfAnchor = "com.apple/dotfiles-openrig";
  pfRulesFile = "/etc/pf.anchors/dotfiles-openrig";

  # Store copies: root-owned and read-only.
  lockCuaserviceDir = pkgs.writeScript "lock-cuaservice-dir.sh"
    (builtins.readFile ./local-hardening/lock-cuaservice-dir.sh);
  watchSecurityPlugins = pkgs.writeScript "watch-security-plugins.sh"
    (builtins.readFile ./local-hardening/watch-security-plugins.sh);
in
{
  # Only the owner connects to the OpenRig daemon on loopback. The main
  # /etc/pf.conf evaluates every anchor under com.apple/*.
  environment.etc."pf.anchors/dotfiles-openrig".text =
    builtins.readFile ./local-hardening/pf-openrig.conf;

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
    ProgramArguments = [ "${lockCuaserviceDir}" ];
    RunAtLoad = true;
    WatchPaths = [ "/private/tmp" "/private/tmp/com.openai.sky.CUAService" ];
  };

  # One queue row to operator-agent@kernel per new SecurityAgent plugin.
  launchd.user.agents.watch-security-plugins.serviceConfig = {
    ProgramArguments = [ "${watchSecurityPlugins}" ];
    RunAtLoad = true;
    WatchPaths = [ "/Library/Security/SecurityAgentPlugins" ];
    EnvironmentVariables.RIG = "/etc/profiles/per-user/${owner}/bin/rig";
  };
}
