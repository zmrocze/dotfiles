# general = shared by all nix-darwin (macOS) hosts
{
  config,
  lib,
  pkgs,
  ...
}:
{
  imports = [
    ../common/username.nix
    ../common/nix.nix
  ];

  # nix-darwin doesn't create the main user (macOS does), only describes it.
  # system.primaryUser (below) is the user that user-level options (homebrew, system.defaults) apply to.
  users.users.${config.username}.home = "/Users/${config.username}";

  nix = {
    # shared nix settings in ../common/nix.nix
    gc.interval = {
      Weekday = 0;
      Hour = 3;
      Minute = 0;
    };
    # `auto-optimise-store` is known to corrupt the store on darwin, optimise periodically instead.
    optimise.automatic = true;
    # Apple Silicon: also build and run x86_64-darwin (Intel) packages, through Rosetta 2
    # (installed by the activation script below)
    settings.extra-platforms = lib.mkIf pkgs.stdenv.hostPlatform.isAarch64 [ "x86_64-darwin" ];
  };

  # Homebrew itself must be installed manually (https://brew.sh), nix-darwin only drives it.
  # Casks are declared in ./packages.nix.
  homebrew = {
    enable = true;
    onActivation = {
      autoUpdate = true;
      upgrade = true;
      # uninstall formulae/casks that aren't declared here
      cleanup = "zap";
      # Without this, brew bundle prints nothing until an install or upgrade has finished, so a slow
      # download (or a password prompt) looks like a freeze after the last "Using <cask>" line.
      extraFlags = [ "--verbose" ];
    };
  };

  time.timeZone = "Europe/Warsaw";

  security.pam.services.sudo_local.touchIdAuth = true;

  system = {
    primaryUser = config.username;

    # Rosetta 2 (x86_64 on Apple Silicon), used by colima (`rosetta = true` in home-manager/darwin.nix)
    # for fast linux/amd64 containers. nix-darwin has no option for it, so install it on activation
    # if missing; a no-op once installed.
    activationScripts.postActivation.text = ''
      if [ "$(/usr/bin/uname -m)" = arm64 ] && [ ! -e /Library/Apple/usr/libexec/oah/libRosettaRuntime ]; then
        echo "installing Rosetta 2..." >&2
        /usr/sbin/softwareupdate --install-rosetta --agree-to-license
      fi
    '';

    # TODO: system.defaults (Dock, Finder, keyboard, trackpad, ...)

    # https://nix-darwin.github.io/nix-darwin/manual/index.html#opt-system.stateVersion
    stateVersion = 6;
  };
}
