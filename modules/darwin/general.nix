# general = shared by all nix-darwin (macOS) hosts
{ config, ... }:
{
  imports = [
    ../common/username.nix
    ../common/nix.nix
  ];

  # nix-darwin doesn't create the main user (macOS does), only describes it.
  # primaryUser is the user that user-level options (homebrew, system.defaults) apply to.
  system.primaryUser = config.username;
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
    };
  };

  time.timeZone = "Europe/Warsaw";

  security.pam.services.sudo_local.touchIdAuth = true;

  # TODO: system.defaults (Dock, Finder, keyboard, trackpad, ...)

  # https://nix-darwin.github.io/nix-darwin/manual/index.html#opt-system.stateVersion
  system.stateVersion = 6;
}
