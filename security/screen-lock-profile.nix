# Tangled from README.org
# Screen lock configuration profile (VID-882). See "Security watch" → "Host
# settings" in README.org.
{ lib }:
let
  # PayloadIdentifier decides whether an install replaces a profile, so these
  # two strings must stay as they are.
  profileId = "com.github.vidbina.dotfiles.screen-lock";
  payloadId = "${profileId}.screensaver";

  # A UUID derived from a name: the SHA-256 hex digest cut into 8-4-4-4-12,
  # with the version nibble set to 8 (custom, RFC 9562) and the variant
  # nibble to 8, 9, a or b (RFC 4122).
  uuidFor = name:
    let
      h = builtins.hashString "sha256" name;
      part = start: len: builtins.substring start len h;
      variant = {
        "0" = "8"; "1" = "9"; "2" = "a"; "3" = "b";
        "4" = "8"; "5" = "9"; "6" = "a"; "7" = "b";
        "8" = "8"; "9" = "9"; "a" = "a"; "b" = "b";
        "c" = "8"; "d" = "9"; "e" = "a"; "f" = "b";
      }.${part 16 1};
    in
    lib.toUpper "${part 0 8}-${part 8 4}-8${part 13 3}-${variant}${part 17 3}-${part 20 12}";
in
lib.generators.toPlist { escape = true; } {
  PayloadType = "Configuration";
  PayloadVersion = 1;
  PayloadIdentifier = profileId;
  PayloadUUID = uuidFor profileId;
  PayloadDisplayName = "Screen lock: ask for password immediately";
  PayloadDescription = "Requires the password (or Touch ID) as soon as the screen saver starts or the display sleeps. From vidbina/dotfiles README.org (VID-882).";
  PayloadScope = "System";
  PayloadRemovalDisallowed = false;
  PayloadContent = [
    {
      PayloadType = "com.apple.screensaver";
      PayloadVersion = 1;
      PayloadIdentifier = payloadId;
      PayloadUUID = uuidFor payloadId;
      PayloadDisplayName = "Screen saver password";
      askForPassword = true;
      askForPasswordDelay = 0;
    }
  ];
}
