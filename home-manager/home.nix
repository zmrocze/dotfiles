# This is your home-manager configuration file
# Use this to configure your home environment (it replaces ~/.config/nixpkgs/home.nix)
{ username, pkgs, ... }:
{
  # You can import other home-manager modules here
  imports = [
    ./packages.nix
    zsh/zsh.nix
    gnome/gnome.nix
    openclaw/default.nix
    #  inputs.nur.nixosModules.nur
  ];

  home = {
    # https://nixos.wiki/wiki/FAQ/When_do_I_update_stateVersion
    stateVersion = "22.11";
    inherit username;
    homeDirectory = "/home/${username}";
  };

  # home.file = { ".config/user-dirs.dirs".source = ./config/user-dirs.dirs; };

  # Add stuff for your user as you see fit:
  # programs.neovim.enable = true;

  # Enable home-manager and git
  programs = {
    home-manager.enable = true;
    git = {
      enable = true;
      signing.format = "openpgp";
      settings = {
        user = {
          name = "zmrocze";
          email = "karolochmanmilarski@gmail.com";
        };
        init.defaultBranch = "main";
        core.editor = "micro";
        credential = {
          credentialStore = "secretservice";
          helper = "${pkgs.git-credential-manager}/bin/git-credential-manager";
          # "${config.nur.repos.utybo.git-credential-manager}/bin/git-credential-manager";

        };
      };
    };
    difftastic.enable = true;
    direnv = {
      enable = true;
      enableZshIntegration = true;
      nix-direnv.enable = true;
    };
    # dconf.enable = true;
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

  # https://discourse.nixos.org/t/home-manager-nerdfonts/11226
  fonts.fontconfig.enable = true;

  # Nicely reload system units when changing configs
  systemd.user.startServices = "sd-switch";
}
