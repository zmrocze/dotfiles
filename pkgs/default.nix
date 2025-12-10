{ nixpkgs, nixpkgs-23-05, nixpkgs-24-11, nixpkgs-unstable, my-lib, nixai
, nixpkgs-unstable-fresher, claude-desktop, claro }: rec {
  pkgsFor = system:
    import nixpkgs {
      inherit system;
      overlays = [
        my-lib.overlays.default
        # (final: _: local-lib'.overlay' final )
        (_: _:
          let
            pkgs2305 = pkgs2305For system;
            pkgs2411 = pkgs2411For system;
            # pkgs2405 = pkgs2405For system;
            pkgsUnstable = pkgsUnstableFor system;
          in {
            inherit (pkgs2305) aliza;
            inherit (pkgs2411) sedutil;
            # nixpkgs-23-05.haskellPackages.cabal-plan =
            #   pkgs2305.haskellPackages.cabal-plan;
            inherit (pkgsUnstableFresherFor system) bitwig-studio;
            inherit (pkgsUnstable)
              claude-code # bitwig-studio
              warp-terminal; # newer, hopefully not broken

            inherit (claro.packages.${system}) claro;

            # from flakes
            nixai = nixai.packages.${system}.default;
            claude-desktop =
              claude-desktop.packages.${system}.claude-desktop-with-fhs;
          })
      ];
      config = {
        permittedInsecurePackages =
          [ "dotnet-sdk-6.0.428" "dotnet-runtime-6.0.36" ];
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
  pkgs2305For = system:
    import nixpkgs-23-05 {
      inherit system;
      config = {
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
  pkgs2411For = system:
    import nixpkgs-24-11 {
      inherit system;
      overlays = [
        (_: pkgs: {
          sedutil = pkgs.sedutil.overrideAttrs (oldAttrs: {
            patches = (oldAttrs.patches or [ ]) ++ [
              # Add support for enabling unlocking when resuming from sleep
              # See: https://github.com/Drive-Trust-Alliance/sedutil/pull/190
              (builtins.fetchurl {
                url =
                  "https://patch-diff.githubusercontent.com/raw/Drive-Trust-Alliance/sedutil/pull/190.patch";
                sha256 = "1929i4998d6rd8ss0r4gi82fl2hjgh5x5b5w9y76d6842vp4n089";
              })
            ];
          });
        })
      ];
      config = {
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
  pkgsUnstableFor = system:
    import nixpkgs-unstable {
      inherit system;
      config = {
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
  pkgsUnstableFresherFor = system:
    import nixpkgs-unstable-fresher {
      inherit system;
      config = {
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
}
