# This is your home-manager configuration file, shared by Linux and macOS.
# Platform-specific parts: ./linux.nix, ./darwin.nix. Per-host compositions: ./hosts.
{ username, pkgs, ... }:
{
  # You can import other home-manager modules here
  imports = [
    zsh/zsh.nix
    #  inputs.nur.nixosModules.nur
  ];

  home = {
    # https://nixos.wiki/wiki/FAQ/When_do_I_update_stateVersion
    stateVersion = "22.11";
    inherit username;
  };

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
        # credential.credentialStore is platform-specific
        credential.helper = "${pkgs.git-credential-manager}/bin/git-credential-manager";
        # "${config.nur.repos.utybo.git-credential-manager}/bin/git-credential-manager";
      };
    };
    difftastic.enable = true;
    direnv = {
      enable = true;
      enableZshIntegration = true;
      nix-direnv.enable = true;
    };
  };

  # https://discourse.nixos.org/t/home-manager-nerdfonts/11226
  fonts.fontconfig.enable = true;
}
