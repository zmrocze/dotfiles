# macOS-only home-manager configuration.
# Packages (nix + brew casks) are in modules/darwin/packages.nix.
{ username, ... }:
{
  imports = [ ./openclaw-darwin.nix ];

  home.homeDirectory = "/Users/${username}";

  programs.git.settings = {
    user.email = "karol.ochman-milarski@synerise.com";
    credential = {
      credentialStore = "keychain";
      # self-hosted GitLab isn't auto-detected by git-credential-manager
      "https://gitlab.synerise.com".provider = "gitlab";
    };
  };

  # docker engine in a lima VM, run as a launchd agent; docker cli comes from packages.nix
  services.colima.enable = true;
}
