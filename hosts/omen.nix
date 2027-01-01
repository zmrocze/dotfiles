{ mypkgs, ... }:
{
  imports = [
    ../modules/nixos/general.nix
    ./hardware/framework.nix
    ../modules/nixos/virtualization.nix
    ../modules/nixos/app-shortcuts.nix
  ];
  username = "zmrocze";
  hostname = "omen";
  nixpkgs.pkgs = mypkgs;

  # Also in home-manager. Claude desktop drops ~/.nix-profile/bin from its PATH, so without a
  # system-wide firefox the links it opens fall back to gnome-text-editor.
  environment.systemPackages = [ mypkgs.firefox ];
}
