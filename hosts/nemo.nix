# MacBook, Apple Silicon (M2 Pro)
{ mypkgs, ... }:
{
  imports = [
    ../modules/darwin/general.nix
    ../modules/darwin/packages.nix
  ];
  username = "zwierzy";
  hostname = "nemo";
  nixpkgs.pkgs = mypkgs;
  nixpkgs.hostPlatform = "aarch64-darwin";
}
