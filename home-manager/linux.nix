# Linux-only home-manager configuration
{ username, pkgs, ... }:
{
  imports = [
    ./packages.nix
    gnome/gnome.nix
    openclaw/default.nix
  ];

  home.homeDirectory = "/home/${username}";

  # home.file = { ".config/user-dirs.dirs".source = ./config/user-dirs.dirs; };

  programs.git.settings = {
    user.email = "karolochmanmilarski@gmail.com";
    credential = {
      helper = "${pkgs.git-credential-manager}/bin/git-credential-manager";
      credentialStore = "secretservice";
    };
  };

  xdg.desktopEntries = {
    warp-terminal = {
      name = "Warp Terminal";
      genericName = "Terminal";
      comment = "Warp Terminal for Linux";
      exec = "warp-terminal";
      icon = "dev.warp.Warp.png";
      terminal = false;
      categories = [ "TerminalEmulator" ];
    };
  };

  # Nicely reload system units when changing configs
  systemd.user.startServices = "sd-switch";
}
