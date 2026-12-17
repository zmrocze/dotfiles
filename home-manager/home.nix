# This is your home-manager configuration file, shared by Linux and macOS.
# Platform-specific parts: ./linux.nix, ./darwin.nix. Per-host compositions: ./hosts.
{ username, ... }:
{
  # You can import other home-manager modules here
  imports = [
    zsh/zsh.nix
    ./ghostty.nix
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
        # user.email is platform-specific (personal on linux, work on mac)
        user.name = "zmrocze";
        init.defaultBranch = "main";
        core.editor = "micro";
        # credential.helper and credential.credentialStore are platform-specific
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
