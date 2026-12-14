# Syncthing as a home-manager user service (previously the NixOS system service on omen).
{ config, ... }:
{
  services.syncthing = {
    enable = true;
    # Reuse the state dir of the former NixOS service (configDir = databaseDir there),
    # keeping device id, keys and folder config. Default folder for new synced folders stays ~/.Shared.
    extraOptions = [ "--home=${config.home.homeDirectory}/.Shared/.config/syncthing" ];
  };
}
