# Tangled from README.org
# This is a nix-darwin config
{ pkgs, lib, inputs, config, username, ... }:
with lib;
{
  imports = [
    # import modules into our nix-darwin config
    ./emacs/nix-darwin.nix
    ./system/darwin
  ];

  # List packages installed in system profile. To search by name, run:
  # $ nix-env -qaP | grep wget
  environment.systemPackages = with pkgs; [
    # common Darwin packages
    # cask links no CLI; seats rebuild PATH without Ghostty's app dir
    (runCommand "ghostty-cli" { } ''
      mkdir -p $out/bin
      ln -s /Applications/Ghostty.app/Contents/MacOS/ghostty $out/bin/ghostty
    '')
    potrace
    vtracer
    pdftk
    hunspell
    hunspellDicts.nl_NL
    hunspellDicts.en_US
    hunspellDicts.de_DE
    hunspellDicts.he_IL
    hunspellDicts.es-any
    hunspellDicts.fr-any
  ] ++ (if stdenv.hostPlatform.system == "aarch64-darwin" then [
    # ARM-only packages

  ] else [
    # Intel-only packages

  ]);

  environment.interactiveShellInit = lib.strings.concatStrings [

  ];

  # General nix-darwin settings
  security.pam.services.sudo_local = {
    enable = true;
    reattach = true;
    touchIdAuth = true;
  };
  users.users.${username} = {
    home = "/Users/${username}";
  };
  # GUI apps (Dock/Finder launches) never source a shell, so they inherit
  # launchd's PATH, which knows nothing about nix. Widen it so GUI apps can
  # shell out to nix-managed tools — cmux needs `gh` for its PR badges.
  launchd.user.envVariables.PATH = [
    "/opt/homebrew/bin"
    "/opt/homebrew/sbin"
    "/Users/${username}/.nix-profile/bin"
    "/etc/profiles/per-user/${username}/bin"
    "/run/current-system/sw/bin"
    "/nix/var/nix/profiles/default/bin"
    "/usr/local/bin"
    "/usr/bin"
    "/bin"
    "/usr/sbin"
    "/sbin"
  ];

  nix = {
    enable = true;
    package = pkgs.nix;

    # Necessary for using flakes on this system.
    settings = {
      experimental-features = "nix-command flakes";
      # Adding trusted users for devenv to use Cachix
      trusted-users = [
        "root"
        username
      ];

      extra-substituters = [ "https://devenv.cachix.org" ];
      extra-trusted-public-keys = [ "devenv.cachix.org-1:w1cLUi8dv3hnoSPGAuibQv+f9TZLr6cv/Hm9XgU50cw=" ];
    };
  };

  programs.gnupg.agent = {
    enable = true;
    enableSSHSupport = false;
  };

  # Create /etc/zshrc that loads the nix-darwin environment.
  # NOTE: Copied from common.nix
  programs.zsh = {
    enable = true; # default shell on catalina
    enableSyntaxHighlighting = true;
    # Used to be initExtraBeforeCompInit
    # in nix-darwin, interactiveShellInit is called before compinit
    # see https://github.com/LnL7/nix-darwin/blob/80bb201f4925cdda5a7a3c7b1900fb26bb2af2e8/modules/programs/zsh/default.nix#L168-L176

    promptInit = ''
      setopt histignorespace # keeps lines preceded with SPACE out of history

      setopt INTERACTIVE_COMMENTS  # allow inline comments like this one
      # https://github.com/akermu/emacs-libvterm#directory-tracking-and-prompt-tracking
      vterm_printf(){
          if [ -n "$TMUX" ] && ([ "''${TERM%%-*}" = "tmux" ] || [ "''${TERM%%-*}" = "screen" ] ); then
              # Tell tmux to pass the escape sequences through
              printf "\ePtmux;\e\e]%s\007\e\\" "$1"
          elif [ "''${TERM%%-*}" = "screen" ]; then
              # GNU screen (screen, screen-256color, screen-256color-bce)
              printf "\eP\e]%s\007\e\\" "$1"
          else
              printf "\e]%s\e\\" "$1"
          fi
      }
      if [[ "$INSIDE_EMACS" = 'vterm' ]]; then
          alias clear='vterm_printf "51;Evterm-clear-scrollback";tput clear'
      fi
      vterm_prompt_end() {
          vterm_printf "51;A";
      }
      setopt PROMPT_SUBST
      PROMPT="%K{205} %k%S%B↪%b%s %(?.%F{green}√.%F{red}%?)%f" # 256-color pink block (#FF5FAF) + standout ↪: two adjacent visual signals anchor the prompt in busy output
      PROMPT="$PROMPT → %F{yellow}%~%f" # pwd
      PROMPT="$PROMPT @ %F{magenta}%D{%Y.%m.%d} %B%F{blue}%T%f%b" # date/time
      PROMPT="$PROMPT"$'\n'
      PROMPT="$PROMPT%F{green}>%f " # prompt
      PROMPT=$PROMPT'%{$(vterm_prompt_end)%}'
      vterm_cmd() {
          local vterm_elisp
          vterm_elisp=""
          while [ $# -gt 0 ]; do
              vterm_elisp="$vterm_elisp""$(printf '"%s" ' "$(printf "%s" "$1" | sed -e 's|\\|\\\\|g' -e 's|"|\\"|g')")"
              shift
          done
          vterm_printf "51;E$vterm_elisp"
      }

      # Workaround to open new tab at pwd
      # See https://apple.stackexchange.com/a/340778
      # http://superuser.com/a/315029/4952
      # Set Apple Terminal.app to resume directory... still necessary 2018-10-26
      if [[ $TERM_PROGRAM == "Apple_Terminal" ]] && [[ -z "$INSIDE_EMACS" ]] {
        function chpwd {
          local SEARCH=' '
          local REPLACE='%20'
          local PWD_URL="file://$HOSTNAME''${PWD//$SEARCH/$REPLACE}"
          printf '\e]7;%s\a' "$PWD_URL"
        }
        chpwd
      }

      # Use vim bindings in zsh
      bindkey -v
      # https://unix.stackexchange.com/a/30169
      bindkey '^R' history-incremental-search-backward
    '';
  };

  # Set Git commit hash for darwin-version.
  system = {
    configurationRevision = inputs.self.rev or inputs.self.dirtyRev or null;

    keyboard.enableKeyMapping = true;
    keyboard.remapCapsLockToControl = true;

  # Used for backwards compatibility, please read the changelog before changing.
  # $ darwin-rebuild changelog
    stateVersion = mkDefault 4;

    primaryUser = username;
    defaults.NSGlobalDomain.ApplePressAndHoldEnabled = false;

    defaults.CustomUserPreferences = {
      "com.apple.trackpad" = {
        forceClick = false;
      };
      "com.apple.AppleMultitouchTrackpad" = {
        TrackpadThreeFingerTapGesture = 2;
      };
    };

    defaults.CustomUserPreferences = {
      "com.apple.spaces" = {
        "spans-displays" = false;
      };
    };

    # Screen lock (VID-859): ask for the password immediately. macOS 27 ignores
    # these user defaults (observed 12-30, VID-882); the profile below sets it once
    # the owner installs it (owner step 3). Kept so the intent is on record and
    # older macOS that still reads them gets it.
    defaults.screensaver = {
      askForPassword = true;
      askForPasswordDelay = 0;
    };
    # Automatic security updates (VID-859): security responses and system data
    # files install on their own; full macOS upgrades don't.
    defaults.CustomSystemPreferences."/Library/Preferences/com.apple.SoftwareUpdate" = {
      AutomaticCheckEnabled = true;
      AutomaticDownload = true;
      CriticalUpdateInstall = true;
      ConfigDataInstall = true;
    };

    activationScripts.postActivation.text = lib.mkAfter ''
      if [ -d /Applications/Xcode.app/Contents/Developer ]; then
        echo "selecting /Applications/Xcode.app as the system Xcode..." >&2
        /usr/bin/xcode-select --switch /Applications/Xcode.app/Contents/Developer
      fi
    '';
  };

  # App firewall (VID-859, VID-858): on, stealth, and ask before letting a signed
  # app accept incoming connections, so Skydive's ports can be denied.
  networking.applicationFirewall = {
    enable = true;
    enableStealthMode = true;
    allowSignedApp = false;
  };

  # Screen lock profile (VID-882): the switch only places the file; the owner
  # installs it (owner step 3).
  environment.etc."dotfiles/screen-lock.mobileconfig".text =
    import ./security/screen-lock-profile.nix { inherit lib; };

  homebrew = {
    enable = true;
    global = {
      autoUpdate = true; # same as default
    };
    onActivation = {
      # VID-806: every switch fetches the latest Homebrew and upgrades what's outdated.
      # Pins live in nix, not here. Greedy stays off (no greedyCasks, no per-cask
      # greedy), so casks that update themselves aren't fought: see "Upgrades on
      # every switch" in README.org.
      autoUpdate = true;

      cleanup = "uninstall";
      extraFlags = [
        "--verbose"
      ];
      upgrade = true;
    };
    taps = [
      "FelixKratz/formulae"
      "docker/tap"
      "anomalyco/tap"
    ];
    brews = [
      "pinentry-mac"

      "coreutils"
      "wimlib"
      "micromamba"
      {
        name = "FelixKratz/formulae/borders";
        start_service = true;
        restart_service = "changed";
      }
      "wireguard-tools"
      "pidof"
      "usbutils"
      "pcalc"
      "duti"
      "anomalyco/tap/opencode"
      "herdr"
      "mise"
      "rustup"
      "ollama"
      "llmfit"
      "pi-coding-agent"
    ];
    casks = builtins.filter (x: x != null) [
      "knockknock"
      "lulu"

      "zed"
      "grok-build-app"
      "copilot-cli"
      "android-file-transfer"
      "1password"
      "1password-cli"
      "iterm2"
      "kitty"
      "ghostty"
      "cmux"
      "rex-app"
      "kap"
      "shottr"
      "drawio"
      "figma"
      "open-design"
      "framer"
      "paper-design"
      "rive"
      "docker-desktop"
      "docker/tap/sbx"
      "utm"
      "raycast"
      (if pkgs.stdenv.hostPlatform.system == "x86_64-darwin" then "aldente" else null)
      "obs" # for streaming
      "spotify"
      "tidal"
      "iina"
      "steam"
      "google-chrome"
      "firefox@developer-edition"
      "discord"
      "signal"
      "slack"
      "telegram"
      "whatsapp"
      "zoom"
      "google-drive"
      "obsidian" # best-in-class with mobile app support
      "linear"
      "claude"
      "claude-code@latest"
      "anthropics/tap/ant"
      "granola"
      "antigravity-cli"
      "grok-build"
      (if pkgs.stdenv.hostPlatform.system == "aarch64-darwin" then "chatgpt" else null)
      "codex"
      "t3-code"
      "herdr-app"
    ];
    masApps = {
      "Xcode" = 497799835;
      "1Password for Safari" = 1569813296;
      "WireGuard" = 1451685025;
      "Hidden Bar" = 1452453066;
      "Remarkable Desktop" = 1276493162;
      "Endel" = 1346247457;
      "Amphetamine"= 937984704;
      "Perplexity" = 6714467650;
    };
    enableZshIntegration = true;
  };

  nixpkgs.config.allowUnfreePredicate = pkg: builtins.elem (lib.getName pkg) [
    "vscode"
  ];

  nixpkgs.overlays = [
    (final: prev:
      let
        aug2026 = inputs.nixpkgs-aug2026.legacyPackages.${prev.stdenv.hostPlatform.system};
      in
      {
        inherit (aug2026) nixd wezterm;
      })
  ];

  environment.pathsToLink = [ "/share/myspell" "/share/hunspell" "/share/openrig" ];
  launchd.user.agents.rigawake-auto = {
    serviceConfig = {
      ProgramArguments = [
        "/etc/profiles/per-user/${username}/bin/rigawake"
        "auto"
      ];
      # rig lives in the user profile; osascript and pmset in /usr/bin.
      EnvironmentVariables = {
        PATH = lib.concatStringsSep ":" [
          "/etc/profiles/per-user/${username}/bin"
          "/run/current-system/sw/bin"
          "/usr/bin"
          "/bin"
          "/usr/sbin"
          "/sbin"
        ];
      };
      StartInterval = 300;
      RunAtLoad = true;
      ProcessType = "Background";
      StandardOutPath = "/Users/${username}/Library/Logs/rigawake-auto.log";
      StandardErrorPath = "/Users/${username}/Library/Logs/rigawake-auto.log";
    };
  };
  launchd.user.agents.ollama = {
    serviceConfig = {
      ProgramArguments = [
        # Homebrew-installed binary (VID-594 moved Ollama off nixpkgs).
        "/opt/homebrew/opt/ollama/bin/ollama"
        "serve"
      ];

      # Residency policy. Read by `ollama serve` at startup; clients on the
      # OpenAI-compatible /v1 endpoint cannot override these per request.
      EnvironmentVariables = {
        # How LONG a model stays resident after its last request.
        OLLAMA_KEEP_ALIVE = "5m";
        # How MUCH a resident model costs. The dominant RAM lever — see the
        # measurements above. Ollama's default scales with VRAM and is far
        # more than agent sessions actually use.
        OLLAMA_CONTEXT_LENGTH = "32768";
        # Two models at 32k context fit comfortably in 64 GB.
        OLLAMA_MAX_LOADED_MODELS = "2";
        # Carried over from the untracked brew-generated plist (VID-721).
        OLLAMA_FLASH_ATTENTION = "1";
        OLLAMA_KV_CACHE_TYPE = "q8_0";
      };

      # Start at login, restart on any exit
      RunAtLoad = true;
      KeepAlive = true;
      # Headless daemon, not a foreground app
      ProcessType = "Background";

      # Logs land here; truncate manually if they grow
      StandardOutPath = "/Users/${username}/Library/Logs/ollama.stdout.log";
      StandardErrorPath = "/Users/${username}/Library/Logs/ollama.stderr.log";
    };

    # launchd's default PATH is /usr/bin:/bin:/usr/sbin:/sbin which is too narrow
    path = [
      config.environment.systemPath
    ];
  };
}
