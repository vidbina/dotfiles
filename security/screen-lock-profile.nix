# Tangled from README.org
# Screen lock configuration profile (VID-882). See "Security watch" → "Host
# settings" in README.org.
{ lib }:
lib.generators.toPlist { escape = true; } {
  PayloadType = "Configuration";
  PayloadVersion = 1;
  PayloadIdentifier = "com.github.vidbina.dotfiles.screen-lock";
  PayloadUUID = "5B70882B-F53A-4D76-AA72-3BA21D1FB85A";
  PayloadDisplayName = "Screen lock: ask for password immediately";
  PayloadDescription = "Requires the password (or Touch ID) as soon as the screen saver starts or the display sleeps. From vidbina/dotfiles README.org (VID-882).";
  PayloadScope = "System";
  PayloadRemovalDisallowed = false;
  PayloadContent = [
    {
      PayloadType = "com.apple.screensaver";
      PayloadVersion = 1;
      PayloadIdentifier = "com.github.vidbina.dotfiles.screen-lock.screensaver";
      PayloadUUID = "3948D3EF-B255-4B88-AF98-25EEBE04E9B7";
      PayloadDisplayName = "Screen saver password";
      askForPassword = true;
      askForPasswordDelay = 0;
    }
  ];
}
