# macOS-only home-manager configuration.
# Packages (nix + brew casks) are in modules/darwin/packages.nix.
{ username, ... }:
{
  imports = [ ./openclaw-darwin.nix ];

  home.homeDirectory = "/Users/${username}";

  programs.git.settings = {
    user.email = "karol.ochman-milarski@synerise.com";
    credential = {
      # installed as a brew cask (modules/darwin/packages.nix); the nix package fails to build on darwin
      helper = "/usr/local/share/gcm-core/git-credential-manager";
      credentialStore = "keychain";
      # self-hosted GitLab isn't auto-detected by git-credential-manager
      "https://gitlab.synerise.com".provider = "gitlab";
    };
  };

  # docker engine in a lima VM, run as a launchd agent; docker cli comes from packages.nix
  services.colima.enable = true;

  # Terminal; the app is a brew cask (modules/darwin/packages.nix), this writes ~/.config/ghostty/config
  programs.ghostty = {
    enable = true;
    package = null;
    settings = {
      font-family = "MesloLGS NF"; # powerlevel10k's font, installed in modules/darwin/packages.nix
      font-size = 22;
    };
  };
}
