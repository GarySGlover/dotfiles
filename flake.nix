{
  description = "Clover Nix Configuration";

  nixConfig = {
    extra-experimental-features = "nix-command flakes";
    extra-substituters = "https://nix-community.cachix.org";
    extra-trusted-public-keys = "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs=";
  };

  inputs = {
    nixpkgs.url = "nixpkgs/nixpkgs-unstable";
    den = {
      # Same rev as nix-config's lock: the namespace is evaluated on both sides.
      url = "github:denful/den/12b2146708a7bc96f26604ae6dd4fd1d0c0d4691";
    };
    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
    };
    import-tree = {
      url = "github:vic/import-tree";
    };
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    flake-aspects = {
      url = "github:vic/flake-aspects";
    };
    wrappers = {
      url = "github:lassulus/wrappers";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    stylix = {
      url = "github:nix-community/stylix";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-parts.follows = "flake-parts";
    };
    fourleafclover-nix-config = {
      # Temporary, migration-only: the local nix-config worktree, so the
      # migrated aspects/packages are exercised here before they are published.
      url = "path:/home/clover/src/fourleafclover--nix-config__home__code/.git_dotfiles-migration";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    inputs@{
      flake-parts,
      ...
    }:
    flake-parts.lib.mkFlake { inherit inputs; } (
      {
        # top@{
        # config,
        # withSystem,
        # moduleWithSystem,
        ...
      }:
      {
        imports = [
          inputs.flake-aspects.flakeModule
          (inputs.import-tree ./modules)
          inputs.den.flakeModule
          (inputs.den.namespace "nixconfig" [ inputs.fourleafclover-nix-config ])
        ];
        flake =
          let
            system = if builtins ? currentSystem then builtins.currentSystem else "x86_64-linux";
            lib = pkgs.lib;
            pkgs = import inputs.nixpkgs {
              inherit system;
              config = import ./config.nix { inherit lib; };
              overlays = [ inputs.fourleafclover-nix-config.overlays.default ];
            };

            extraSpecialArgs = {
              inherit pkgs inputs;
              self = inputs.self;
            };

          in
          {
            homeConfigurations = {
              "gary_glover@next.co.uk" = inputs.home-manager.lib.homeManagerConfiguration {
                inherit pkgs extraSpecialArgs;
                modules = [
                  (
                    { ... }:
                    {
                      home.username = "gary_glover";
                      home.homeDirectory = "/home/gary_glover";
                      wolf.secretsPath = ./secrets;
                    }
                  )
                ]
                ++ (import ./legacy-modules/users/global);
              };
            };

            devShells.${system} = {
              default = pkgs.mkShell {
                packages = with pkgs; [

                  # Pre-commit
                  pre-commit
                  yamlfmt
                  yamllint

                  # Shell
                  shfmt
                  argbash

                  # Task
                  go-task

                  # Nix
                  nixfmt
                  nixd

                  # Emacs init development
                  glib
                ];
              };
            };
            azureDevops = pkgs.mkShell {
              packages = with pkgs; [
                azure-cli
                checkov
                go-task
                kubectl
                kubelogin
                nixd
                nixfmt-rfc-style
                pre-commit
                shellcheck
                shfmt
                terraform
                terraform-docs
                terraform-ls
                tflint
                yamlfmt
                yamllint
                jq
              ];
            };
          };
        systems = [
          "x86_64-linux"
        ];
      }
    );
}
