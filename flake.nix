{
  description = "Your new nix config";

  # nixConfig = { allow-import-from-derivation = true; };

  inputs = {
    # Nixpkgs
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    nixpkgs-25-05.url = "github:nixos/nixpkgs/nixos-25.05";
    nixpkgs-26-05.url = "github:nixos/nixpkgs/nixos-26.05";
    nixpkgs-unstable.url = "github:nixos/nixpkgs/nixos-unstable";
    nixpkgs-23-05.url = "github:nixos/nixpkgs/nixos-23.05";
    nixpkgs-24-11.url = "github:nixos/nixpkgs/nixos-24.11";
    # nixpkgs-unstable-fresher.url = "github:nixos/nixpkgs/nixos-unstable";
    nur.url = "github:nix-community/NUR";

    # Home manager
    home-manager = {
      # url = "github:nix-community/home-manager/release-25.05";
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # TODO: Add any other flake you might need
    # hardware.url = "github:nixos/nixos-hardware";

    # Shameless plug: looking for a way to nixify your themes and make
    # everything match nicely? Try nix-colors!
    # nix-colors.url = "github:misterio77/nix-colors";

    claro.url = "github:zmrocze/claro";

    nix-darwin = {
      url = "github:nix-darwin/nix-darwin/nix-darwin-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    flake-parts.url = "github:hercules-ci/flake-parts";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";

    my-lib.url = "github:zmrocze/nix-lib";

    powerlevel10k = {
      url = "github:romkatv/powerlevel10k";
      flake = false;
    };

    zsh-directory-history = {
      url = "github:tymm/zsh-directory-history?ref=master";
      flake = false;
    };

    musnix.url = "github:musnix/musnix";

    nix-openclaw.url = "github:openclaw/nix-openclaw";

    # Anthropic's official Linux .deb, auto-bumped daily upstream
    claude-desktop-nix-flake = {
      url = "github:AndrewFarber/claude-desktop-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # zsh-autocomplete = {
    #   url = "github:marlonrichert/zsh-autocomplete";
    #   flake = false;
    # };
  };

  outputs =
    {
      nixpkgs,
      nixpkgs-23-05,
      home-manager,
      flake-parts,
      my-lib,
      nixpkgs-24-11,
      nixpkgs-25-05,
      nixpkgs-unstable,
      nixpkgs-26-05,
      claro,
      nix-openclaw,
      claude-desktop-nix-flake,
      nix-darwin,
      ...
    }@inputs:
    let
      local-lib' = import ./lib { inherit inputs; };
      local-lib = local-lib'.pure // my-lib.lib;
      inherit
        (import ./pkgs {
          inherit
            nixpkgs
            nixpkgs-23-05
            nixpkgs-24-11
            nixpkgs-25-05
            nixpkgs-26-05
            nixpkgs-unstable
            my-lib
            claro
            nix-openclaw
            claude-desktop-nix-flake
            ;
        })
        pkgsFor
        ;
      hostname = "omen";
      username = "zmrocze";
      system = "x86_64-linux";
      darwinSystem = "aarch64-darwin";
    in
    flake-parts.lib.mkFlake { inherit inputs; } rec {
      imports = [ ./pre-commit.nix ];
      systems = [
        system
        darwinSystem
      ];
      perSystem =
        {
          config,
          pkgs,
          system,
          ...
        }:
        {
          _module.args.pkgs = pkgsFor system;
          devShells = {
            default = pkgs.mergeShells config.devShells.pre-commit (
              pkgs.mkShell {
                packages = [ pkgs.just ];
                # inputsFrom = [ pkgs.hello ];
                # shellHook = '''';
              }
            );
          };
          checks =
            if system == "x86_64-linux" then
              {
                "homeConfiguraton_zmrocze@omen" = flake.homeConfigurations."zmrocze@omen".activationPackage;
              }
            else if system == darwinSystem then
              { darwinConfiguration_nemo = flake.darwinConfigurations.nemo.system; }
            else
              { };
        };
      flake = {

        # NixOS configuration entrypoint
        # Available through 'nixos-rebuild --flake .#your-hostname'
        nixosConfigurations = {
          "omen" = nixpkgs.lib.nixosSystem {
            specialArgs = {
              inherit inputs;
              mypkgs = pkgsFor system;
            };
            modules = [ ./hosts/omen.nix ];
          };
          "pendlive" = nixpkgs.lib.nixosSystem {
            specialArgs = {
              inherit inputs;
              mypkgs = pkgsFor system;
              mylib = local-lib;
            };
            modules = [ ./hosts/pendlive.nix ];
          };
          "omen-w-hm" = nixpkgs.lib.nixosSystem {
            specialArgs = {
              inherit inputs;
              mypkgs = pkgsFor system;
            };
            modules = [
              ./hosts/omen.nix
              (local-lib.hm-module-2-nixos-module {
                hm-module = import ./home-manager/hosts/omen.nix;
                extraSpecialArgs = { inherit inputs username; };
              })
            ];
          };
          "barplus" = nixpkgs.lib.nixosSystem {
            specialArgs = {
              inherit inputs local-lib;
              mypkgs = pkgsFor system;
            };
            modules = [ ./hosts/barplus.nix ];
          };
        };

        # nix-darwin (macOS) configuration entrypoint
        # Available through 'darwin-rebuild --flake .#your-hostname'
        darwinConfigurations = {
          "nemo" = nix-darwin.lib.darwinSystem {
            specialArgs = {
              inherit inputs;
              mypkgs = pkgsFor darwinSystem;
            };
            modules = [
              ./hosts/nemo.nix
              (local-lib.hm-module-2-darwin-module {
                hm-module = import ./home-manager/hosts/nemo.nix;
                extraSpecialArgs = {
                  inherit inputs;
                  username = "zwierzy"; # keep in sync with hosts/nemo.nix
                };
              })
            ];
          };
          # Same system, but the switch doesn't upgrade what Homebrew already installed (casks can be
          # hundreds of MB each). Newly declared casks are still installed.
          # Used by `just apply-darwin-nocasks`.
          "nemo-nocasks" = flake.darwinConfigurations.nemo.extendModules {
            modules = [
              (
                { lib, ... }:
                {
                  homebrew.onActivation = {
                    upgrade = lib.mkForce false;
                    autoUpdate = lib.mkForce false;
                  };
                }
              )
            ];
          };
        };

        # Standalone home-manager configuration entrypoint
        # Available through 'home-manager --flake .#your-username@your-hostname'
        homeConfigurations = {
          "${username}@${hostname}" = home-manager.lib.homeManagerConfiguration {
            pkgs = pkgsFor system;
            extraSpecialArgs = { inherit username inputs; };
            modules = [ (import ./home-manager/hosts/omen.nix) ];
          };
        };
      };
    };
}
