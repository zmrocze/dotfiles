# options username, hostname; shared by NixOS and nix-darwin
{ config, lib, ... }:
{
  options = {
    username = lib.mkOption { type = lib.types.str; };
    hostname = lib.mkOption { type = lib.types.str; };
  };

  config = {
    networking.hostName = "${config.hostname}";
  };
}
