# MacBook, Apple Silicon (M2 Pro)
{ config, mypkgs, ... }:
let
  # Karabiner manipulator: physical key `from` behaves as `to`.
  map = from: to: {
    type = "basic";
    from = {
      key_code = from;
      modifiers.optional = [ "any" ];
    };
    to = [ { key_code = to; } ];
  };

  # Remaps (physical key -> behaves as):
  #   fn <-> left control
  #   left option <-> left command
  #   right control <-> right option
  # Physical left option (= command after remap): pressed and released alone within 250ms
  # sends cmd+space (Spotlight) on release. With another key, or held longer, it's a plain command.
  karabinerConfig = {
    profiles = [
      {
        name = "Default";
        selected = true;
        virtual_hid_keyboard.keyboard_type_v2 = "ansi";
        complex_modifications.rules = [
          {
            description = "nemo: modifier swaps; tap left command alone -> Spotlight";
            manipulators = [
              (map "fn" "left_control")
              (map "left_control" "fn")
              (
                (map "left_option" "left_command")
                // {
                  to_if_alone = [
                    {
                      key_code = "spacebar";
                      modifiers = [ "left_command" ];
                    }
                  ];
                  parameters."basic.to_if_alone_timeout_milliseconds" = 250;
                }
              )
              (map "left_command" "left_option")
              (map "right_control" "right_option")
              (map "right_option" "right_control")
            ];
          }
        ];
      }
    ];
  };
in
{
  imports = [
    ../modules/darwin/general.nix
    ../modules/darwin/packages.nix
  ];
  username = "zwierzy";
  hostname = "nemo";
  nixpkgs.pkgs = mypkgs;
  nixpkgs.hostPlatform = "aarch64-darwin";

  # Keyboard remapping is done by Karabiner-Elements (config above).
  # A hidutil mapping (system.keyboard.userKeyMapping) would conflict with it.
  # After first install: open Karabiner-Elements once and approve the driver extension
  # and Input Monitoring in System Settings.
  # The config file is a read-only nix store link, so edit it here, not in the Karabiner GUI.
  homebrew.casks = [ "karabiner-elements" ];
  home-manager.users.${config.username}.xdg.configFile."karabiner/karabiner.json".text =
    builtins.toJSON karabinerConfig;
}
