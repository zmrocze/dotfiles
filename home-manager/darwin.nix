# macOS-only home-manager configuration.
# Packages (nix + brew casks) are in modules/darwin/packages.nix.
{
  username,
  config,
  lib,
  pkgs,
  ...
}:
{
  imports = [ ./openclaw-darwin.nix ];

  home.homeDirectory = "/Users/${username}";

  programs = {
    git = {
      # use Apple's /usr/bin/git: its curl trusts the macOS keychain (Cloudflare WARP's TLS-inspection
      # root CA), nix's openssl-based git doesn't. home-manager still writes the git config.
      package = null;
      settings = {
        user.email = "karol.ochman-milarski@synerise.com";
        credential = {
          # installed as a brew cask (modules/darwin/packages.nix); the nix package fails to build on darwin
          helper = "/usr/local/share/gcm-core/git-credential-manager";
          credentialStore = "keychain";
          # self-hosted GitLab isn't auto-detected by git-credential-manager
          "https://gitlab.synerise.com".provider = "gitlab";
        };
      };
    };

    # Ghostty terminal (shared config in ./ghostty.nix); the app is a brew cask (modules/darwin/packages.nix)
    ghostty = {
      package = null;
      settings.font-size = 22;
    };
  };

  # docker engine in a lima VM, run as a launchd agent; docker cli comes from packages.nix
  services.colima = {
    enable = true;
    # written to colima.yaml, see `colima template`
    profiles.default = {
      isActive = true; # active docker context
      isService = true; # runs as a launchd agent
      settings = {
        # colima ignores the whole file if `runtime` is missing (Config.Empty() checks only runtime)
        # and falls back to its built-in defaults; `arch` would otherwise end up empty
        runtime = "docker";
        arch = "aarch64";
        cpu = 6;
        memory = 8; # GiB
        disk = 100; # GiB, grows on use
        vmType = "vz"; # Apple Virtualization.framework
        mountType = "virtiofs"; # fastest host mounts, needs vz
        rosetta = true; # run amd64 images, needs vz and Rosetta on the host
      };
    };
  };

  # The module's agent PATH (copied from home-manager's services/colima.nix) has no /usr/bin, but
  # colima detects Rosetta with a bare `pgrep oahd` and reports "Rosetta2 is not installed" when
  # pgrep isn't found. Appended last, so the nix tools still come first.
  launchd.agents.colima-default.config.EnvironmentVariables.PATH = lib.mkForce (
    lib.concatStringsSep ":" [
      (lib.makeBinPath (
        with config.services.colima;
        [
          package
          perlPackage
          dockerPackage
          sshPackage
          coreutilsPackage
          curlPackage
          bashPackage
          kubectlPackage
          pkgs.darwin.DarwinTools
        ]
      ))
      "/usr/bin" # pgrep
    ]
  );
}
