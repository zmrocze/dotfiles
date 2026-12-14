{ mypkgs, ... }:
{
  imports = [
    ../modules/nixos/general.nix
    ./hardware/framework.nix
    ../modules/nixos/virtualization.nix
  ];
  username = "zmrocze";
  hostname = "omen";
  nixpkgs.pkgs = mypkgs;
}
