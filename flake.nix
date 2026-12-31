# TODO: Tangle parts of the copied bits from source
# The idea is that my dotfiles becomes the one-stop shop for my entire config
# setup. No more will I work with separate nixos-configuration and home-manager
# setups.
{
  description = "David's Darwin (macOS) system flake";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    # The nixpkgs pin from before the VID-859 bump, kept only for packages
    # that don't build at the newer pin (see the overlay in README.org).
    nixpkgs-aug2026.url = "github:NixOS/nixpkgs/afe3d8ac4395617bdcdac9f188ac8717a062e014";
    flake-utils.url = "github:numtide/flake-utils";
    nix-darwin.url = "github:LnL7/nix-darwin";
    nix-darwin.inputs.nixpkgs.follows = "nixpkgs";
    home-manager.url = "github:nix-community/home-manager";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";
    git-hooks.url = "github:cachix/git-hooks.nix";
    git-hooks.inputs.nixpkgs.follows = "nixpkgs";
    linsk.url = "github:vidbina/linsk/vid/init-nix-flake";
    linsk.inputs.nixpkgs.follows = "nixpkgs";
    vscode-extensions.url = "github:nix-community/nix-vscode-extensions";
    vscode-extensions.inputs.nixpkgs.follows = "nixpkgs";
    devenv.url = "github:cachix/devenv/v2.4.0";
  };

  outputs =
    inputs@{
      self,
      nixpkgs,
      flake-utils,
      nix-darwin,
      home-manager,
      git-hooks,
      ...
    }:
    let
      machines = import ./machines.nix;

      darwinConfigurationFor =
        machine:
        nix-darwin.lib.darwinSystem {
          inherit (machine) system;

          # See https://github.com/LnL7/nix-darwin#using-flake-inputs
          specialArgs = {
            inherit inputs;
            inherit (machine) username;
          };

          modules = [
            ./configuration-darwin.nix
            # https://nix-community.github.io/home-manager/nix-darwin-options.html
            home-manager.darwinModules.home-manager
            {
              home-manager.backupFileExtension = "backup";
              home-manager.useGlobalPkgs = true;
              home-manager.useUserPackages = true;
              home-manager.extraSpecialArgs = {
                inherit inputs;
                inherit (machine) username;
              };
              home-manager.users.${machine.username} = import ./home-darwin.nix;
              home-manager.verbose = true;
            }
          ]
          ++ machine.extraModules;
        };
    in
    flake-utils.lib.eachSystem [ "aarch64-darwin" ] (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        # Python with coverage.py for `make coverage` (README.org, "Where
        # tests run"). The tests start scripts with sys.executable, so the
        # interpreter itself has to carry coverage.py.
        python = pkgs.python3.withPackages (ps: [ ps.coverage ]);
        pre-commit-check = git-hooks.lib.${system}.run {
          src = ./.;
          hooks.gitleaks = {
            enable = true;
            name = "gitleaks";
            entry = "gitleaks git --pre-commit --redact --staged --verbose";
            language = "system";
            pass_filenames = false;
            stages = [ "pre-commit" ];
          };
        };
      in
      {
        checks.pre-commit-check = pre-commit-check;
        devShells.default = pkgs.mkShell {
          packages = [ pkgs.emacs pkgs.gitleaks pkgs.cargo pkgs.rustc python pkgs.uv ];
          inherit (pre-commit-check) shellHook;
          buildInputs = pre-commit-check.enabledPackages;
        };
        # Only what `make coverage` needs, so CI doesn't fetch emacs for it.
        devShells.coverage = pkgs.mkShell {
          packages = [ python pkgs.git ];
        };
      }
    )
    // {
      darwinConfigurations = builtins.listToAttrs (
        map (machine: {
          inherit (machine) name;
          value = darwinConfigurationFor machine;
        }) machines
      );

      # TODO: Bring Linux configuration into scope
      # See https://github.com/vidbina/nixos-configuration
      # nixosConfigurations.""
    };
}
