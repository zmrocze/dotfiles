{
  nixpkgs,
  nixpkgs-23-05,
  nixpkgs-24-11,
  nixpkgs-25-05,
  nixpkgs-26-05,
  nixpkgs-unstable,
  my-lib,
  claro,
  nix-openclaw,
  claude-desktop-nix-flake,
}:
let
  inherit (nixpkgs) lib;
in
rec {
  pkgsFor =
    system:
    let
      isLinux = lib.hasSuffix "-linux" system;
    in
    import nixpkgs {
      inherit system;
      overlays = [
        my-lib.overlays.default
        nix-openclaw.overlays.default
      ]
      # claude-desktop-nix-flake supports linux only (it also wires claude-desktop to a nix-store Claude Code and the Cowork VM deps); on darwin the app comes from the `claude` brew cask
      ++ lib.optional isLinux claude-desktop-nix-flake.overlays.default
      ++ [
        # (final: _: local-lib'.overlay' final )
        (
          _: _:
          let
            pkgs2305 = pkgs2305For system;
            pkgs2411 = pkgs2411For system;
            pkgs2505 = pkgs2505For system;
            pkgs2605 = pkgs2605For system;
            # pkgs2405 = pkgs2405For system;
            pkgsUnstable = pkgsUnstableFor system;
          in
          {
            inherit (pkgs2305) aliza;
            inherit (pkgs2411) sedutil;
            inherit (pkgs2505) helvum;
            inherit (pkgs2605) windsurf;
            # nixpkgs-23-05.haskellPackages.cabal-plan =
            #   pkgs2305.haskellPackages.cabal-plan;

            inherit (pkgsUnstable)
              claude-code
              ; # bitwig-studio
            #   warp-terminal # newer, hopefully not broken
            #   windsurf bitwig-studio;
          }
        )
        (
          final: prev:
          let

            wrapClaro =
              name: package:
              final.symlinkJoin {
                inherit name;
                paths = [ package ];
                nativeBuildInputs = [ final.makeWrapper ];
                postBuild = ''
                  wrapProgram $out/bin/claro \
                    --set LLM_PROVIDER grok \
                    --set LLM_TEMPERATURE 0.1 \
                    --set MEMORY_PROVIDER zep \
                    --set ZEP_USER_ID zmrocze \
                    --set ZEP_USER_FIRST_NAME Karol \
                    --set ZEP_USER_LAST_NAME ""
                '';
              };

            claro-notification-schedule = final.symlinkJoin {
              name = "claro-notification-schedule";
              paths = [ claro.packages.${system}.claro ];
              postBuild = ''
                # Remove the specific binary symlink from the new environment
                rm $out/bin/claro
              '';
            };

          in
          {
            claro = wrapClaro "claro" claro.packages.${system}.claro;
            inherit claro-notification-schedule;
          }
          // lib.optionalAttrs isLinux {
            # Chromium dlopen()s libsecret-1.so.0 for safeStorage; without it on the rpath the app
            # reports "no system keyring" and keeps the sign-in and secrets in plaintext.
            # TODO: drop once AndrewFarber/claude-desktop-nix adds libsecret to runtimeDependencies.
            claude-desktop = prev.claude-desktop.overrideAttrs (old: {
              runtimeDependencies = (old.runtimeDependencies or [ ]) ++ [ final.libsecret ];
            });
            # claro-notification = wrapClaro "claro" (claro.packages.${system}).claro-notification;
            # claro = wrapClaro "claro" (claro.packages.${system}).claro;
          }
        )
      ];
      config = {
        permittedInsecurePackages = [
          "dotnet-sdk-6.0.428"
          "dotnet-runtime-6.0.36"
        ];
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
  pkgs2305For =
    system:
    import nixpkgs-23-05 {
      inherit system;
      config = {
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
  pkgs2411For =
    system:
    import nixpkgs-24-11 {
      inherit system;
      overlays = [
        (_: pkgs: {
          sedutil = pkgs.sedutil.overrideAttrs (oldAttrs: {
            patches = (oldAttrs.patches or [ ]) ++ [
              # Add support for enabling unlocking when resuming from sleep
              # See: https://github.com/Drive-Trust-Alliance/sedutil/pull/190
              (builtins.fetchurl {
                url = "https://patch-diff.githubusercontent.com/raw/Drive-Trust-Alliance/sedutil/pull/190.patch";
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
  pkgs2505For =
    system:
    import nixpkgs-25-05 {
      inherit system;
      config = {
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
  pkgsUnstableFor =
    system:
    import nixpkgs-unstable {
      inherit system;
      config = {
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
  pkgs2605For =
    system:
    import nixpkgs-26-05 {
      inherit system;
      config = {
        allowUnfree = true;
        allowUnfreePredicate = _: true;
      };
    };
}
