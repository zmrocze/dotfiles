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
  # macOS "Switch to Desktop N" shortcuts (symbolic hotkey ids 118..126 = Desktop 1..9),
  # bound to command + N. Command here is the physical option key, after the Karabiner remap.
  # parameters = [ ascii-code virtual-keycode modifier-mask ]
  digitKeyCodes = [
    18
    19
    20
    21
    23
    22
    26
    28
    25
  ]; # keys 1..9
  commandMask = 1048576;
  switchToDesktopHotKeys = builtins.listToAttrs (
    builtins.genList (i: {
      name = toString (118 + i);
      value = {
        enabled = true;
        value = {
          type = "standard";
          parameters = [
            (49 + i)
            (builtins.elemAt digitKeyCodes i)
            commandMask
          ];
        };
      };
    }) 9
  );

  # "Move left/right a space": [ 65535 arrow-keycode ctrl+fn(+shift) ], all disabled
  disabledSpaceArrowHotKeys =
    let
      off = keyCode: mask: {
        enabled = false;
        value = {
          type = "standard";
          parameters = [
            65535
            keyCode
            mask
          ];
        };
      };
    in
    {
      "79" = off 123 8650752; # ctrl + left
      "80" = off 123 8781824; # ctrl + shift + left
      "81" = off 124 8650752; # ctrl + right
      "82" = off 124 8781824; # ctrl + shift + right
    };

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
  homebrew.casks = [ "karabiner-elements" ];
  home-manager.users.${config.username} =
    { lib, ... }:
    {
      # Karabiner wants to write its own config, so install a writable copy (not a nix-store symlink).
      # Each switch overwrites it, so edit the config here; changes made in the Karabiner GUI don't last.
      home.activation.karabinerConfig = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
        target="$HOME/.config/karabiner/karabiner.json"
        run mkdir -p "$(dirname "$target")"
        run rm -f "$target"
        run install -m 644 ${builtins.toFile "karabiner.json" (builtins.toJSON karabinerConfig)} "$target"
      '';
    };

  system = {
    # Global shortcuts: command + 1..9 switches to Desktop (Space) 1..9.
    # A desktop's shortcut only works once that desktop exists (add them in Mission Control).
    # Also disables "Move left/right a space" (ids 79..82, ctrl (+shift) + left/right arrow),
    # so ctrl+arrows reach the terminal for word movement (see home-manager/zsh/zshrc).
    defaults.CustomUserPreferences."com.apple.symbolichotkeys".AppleSymbolicHotKeys =
      switchToDesktopHotKeys // disabledSpaceArrowHotKeys;
    # keep desktops in a fixed order, so number N is always the same desktop
    defaults.dock.mru-spaces = false;
    # reload symbolic hotkeys without logging out
    activationScripts.postActivation.text = ''
      sudo -u ${config.username} /System/Library/PrivateFrameworks/SystemAdministration.framework/Resources/activateSettings -u
    '';
  };
}
