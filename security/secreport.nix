# secreport: regenerate the local security report and open it (VID-864).
# The page is a static file in ~/.local/state/security-watch/report/, opened
# with file://; see secreport.py. Imported into the Darwin home-manager config
# from README.org.
{ pkgs, ... }:

{
  home.packages = [
    (pkgs.writeShellScriptBin "secreport" ''
      exec ${pkgs.python3}/bin/python3 ${./.}/secreport.py "$@"
    '')
  ];
}
