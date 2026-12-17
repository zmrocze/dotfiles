# Ghostty terminal, shared by Linux and macOS (writes ~/.config/ghostty/config).
# macOS overrides in ./darwin.nix (app from a brew cask, bigger font).
# Tab / zoom shortcuts on alt (physical command on the mac): ../lib/app-shortcuts.nix
{
  programs.ghostty = {
    enable = true;
    settings = {
      font-family = "MesloLGS NF"; # powerlevel10k's font, installed with the other packages
    };
  };
}
