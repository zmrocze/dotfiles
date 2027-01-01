# All user packages on macOS, in one place:
#   - nix packages go to the user's home-manager profile,
#   - apps that work better from Homebrew (auto-update, Spotlight, signed .app bundles) are brew casks.
{ config, pkgs, ... }:
{
  config = {
    home-manager.users.${config.username}.home.packages =
      with pkgs;
      let
        coreutils = [
          bat
          bash
          bottom
          dust
          curl
          eza
          fd
          fzf
          gnugrep
          gzip
          gnused
          gnutar
          gnupg
          htop
          just
          less
          lsof
          ncurses
          openssl
          pandoc
          procs
          pv
          rm-improved
          ripgrep
          socat
          tree
          tldr
          unzip
          wget
          which
          xz
          yq
          jq
          zoxide
          zip
        ];
        dev = [
          aichat
          cachix
          claude-code # cli; desktop app is a cask below
          devenv
          difftastic
          docker-client # engine: services.colima in home-manager/darwin.nix
          git-filter-repo
          glab # gitlab cli
          graphviz
          micro
          nix-melt
          nix-tree
          nix-prefetch-git
          rustup
          uv # python pip
          vim
          virtualenv
        ];
        deps = [
          meslo-lgs-nf # font
        ];
      in
      builtins.concatLists [
        coreutils
        dev
        deps
      ];

    homebrew.casks = [
      "claude" # Claude desktop (the nix claude-desktop flake is linux-only)
      "visual-studio-code"
      "firefox"
      "ghostty" # terminal, configured in home-manager/darwin.nix
      "git-credential-manager" # git credential.helper, see home-manager/darwin.nix
      "spotify"
      "keycastr"
    ];
  };
}
