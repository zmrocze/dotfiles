{
  nixpkgs,
  nixpkgs-23-05,
  nixpkgs-24-11,
  nixpkgs-25-05,
  nixpkgs-26-05,
  nixpkgs-unstable,
  my-lib,
  nixai,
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
      # claude-desktop-nix-flake supports linux only; on darwin the app comes from the `claude` brew cask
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

            nixai = nixai.packages.${system}.default;
          }
        )
        (
          final: prev:
          let

            # claude-desktop downloads a generic-linux `claude` (Claude Code) binary into
            # ~/.config/Claude/claude-code/<ver>/claude, which needs /lib64/ld-linux-x86-64.so.2
            # and so doesn't run on NixOS without nix-ld. The app has an unwired
            # CLAUDE_CODE_LOCAL_BINARY override: patch app.asar to honour it and point it at
            # nixpkgs' claude-code. This also stops the app downloading its own binary.
            claude-desktop = prev.claude-desktop.overrideAttrs (old: {
              postInstall = (old.postInstall or "") + ''
                asarRoot="$(mktemp -d)"
                asar extract "$out/lib/claude-desktop/resources/app.asar" "$asarRoot"
                ccdChunk="$(grep -l -F 'process.env.CLAUDE_CODE_LOCAL_BINARY}' "$asarRoot"/.vite/build/*.js || true)"
                if [[ ! -f "$ccdChunk" ]]; then
                  echo "Could not find CLAUDE_CODE_LOCAL_BINARY hook in Claude Desktop" >&2
                  exit 1
                fi
                perl -0pi -e '
                  s{process\.env\.CLAUDE_CODE_LOCAL_BINARY\}}{process.env.CLAUDE_CODE_LOCAL_BINARY&&(this.localBinaryInitPromise=this.initLocalBinary(process.env.CLAUDE_CODE_LOCAL_BINARY))\}} or die "failed to patch CLAUDE_CODE_LOCAL_BINARY\n";
                ' "$ccdChunk"
                rm "$out/lib/claude-desktop/resources/app.asar"
                asar pack --unpack "*.node" "$asarRoot" "$out/lib/claude-desktop/resources/app.asar"
              '';
              preFixup = old.preFixup + ''
                gappsWrapperArgs+=(
                  --set-default CLAUDE_CODE_LOCAL_BINARY ${final.claude-code}/bin/claude
                  # --prefix PATH : ${"$"}{final.lib.makeBinPath [ final.nodejs final.uv final.git ]}
                )
              '';
            });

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
            inherit claude-desktop;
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
