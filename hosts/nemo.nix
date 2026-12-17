# MacBook, Apple Silicon (M2 Pro)
{ config, mypkgs, ... }:
let
  # Karabiner simple modification: physical key `from` behaves as `to`.
  # Simple modifications run before complex ones, so complex rules below see the remapped keys
  # (e.g. physical fn already is control there).
  remap = from: to: {
    from.key_code = from;
    to = [ { key_code = to; } ];
  };

  # Karabiner complex manipulator: control + `key` -> command + `key`, only in the given apps.
  bundleIds = {
    browsers = [ "^org\\.mozilla\\.firefox$" ];
    terminals = [ "^com\\.apple\\.Terminal$" ];
  };
  ctrlToCmd = apps: key: {
    type = "basic";
    from = {
      key_code = key;
      modifiers = {
        mandatory = [ "control" ];
        optional = [ "shift" ];
      };
    };
    to = [
      {
        key_code = key;
        modifiers = [ "left_command" ];
      }
    ];
    conditions = [
      {
        type = "frontmost_application_if";
        bundle_identifiers = apps;
      }
    ];
  };

  # Remaps (physical key -> behaves as):
  #   fn <-> left control
  #   left option <-> left command
  #   right option <-> right command
  #   ` ~ key <-> § key (grave_accent_and_tilde <-> non_us_backslash)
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

  # Menu-item shortcuts for all apps (System Settings > Keyboard > Keyboard Shortcuts > App Shortcuts).
  # Matched by menu item title: full screen (View/Window menu) and macOS window tiling
  # (Window > Move & Resize > Left/Right). Encoding: "@" = command, arrows are U+F700..U+F703.
  # These take precedence over an app's own command+arrow (e.g. line start/end in text fields).
  windowMenuShortcuts =
    let
      cmdArrow = hex: "@" + builtins.fromJSON ''"\u${hex}"'';
    in
    {
      "Enter Full Screen" = cmdArrow "F700"; # command + up
      "Exit Full Screen" = cmdArrow "F701"; # command + down
      "Left" = cmdArrow "F702"; # command + left: tile to left half
      "Right" = cmdArrow "F703"; # command + right: tile to right half
    };

  karabinerConfig = {
    profiles = [
      {
        name = "Default";
        selected = true;
        virtual_hid_keyboard.keyboard_type_v2 = "ansi";
        simple_modifications = [
          (remap "fn" "left_control")
          (remap "left_control" "fn")
          (remap "left_option" "left_command")
          (remap "left_command" "left_option")
          (remap "right_option" "right_command")
          (remap "right_command" "right_option")
          (remap "grave_accent_and_tilde" "non_us_backslash")
          (remap "non_us_backslash" "grave_accent_and_tilde")
        ];
        complex_modifications.rules = [
          {
            # left_command here is the physical left option (after the simple modifications)
            description = "nemo: tap left command alone -> Spotlight";
            manipulators = [
              {
                type = "basic";
                from = {
                  key_code = "left_command";
                  modifiers.optional = [ "any" ];
                };
                to = [ { key_code = "left_command"; } ];
                to_if_alone = [
                  {
                    key_code = "spacebar";
                    modifiers = [ "left_command" ];
                  }
                ];
                parameters."basic.to_if_alone_timeout_milliseconds" = 250;
              }
            ];
          }
          {
            # control here is the physical fn key (after the simple modifications)
            description = "nemo: ctrl+t/w new/close tab (browser, terminal), ctrl+l address bar (browser)";
            manipulators = [
              (ctrlToCmd (bundleIds.browsers ++ bundleIds.terminals) "t")
              (ctrlToCmd (bundleIds.browsers ++ bundleIds.terminals) "w")
              (ctrlToCmd bundleIds.browsers "l")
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
    defaults = {
      CustomUserPreferences = {
        # Global shortcuts: command + 1..9 switches to Desktop (Space) 1..9.
        # A desktop's shortcut only works once that desktop exists (add them in Mission Control).
        # Also disables "Move left/right a space" (ids 79..82, ctrl (+shift) + left/right arrow),
        # so ctrl+arrows reach the terminal for word movement (see home-manager/zsh/zshrc).
        "com.apple.symbolichotkeys".AppleSymbolicHotKeys =
          switchToDesktopHotKeys // disabledSpaceArrowHotKeys;
        # command + up/down: enter/exit full screen, command + left/right: tile to left/right half.
        # Apps read these at launch, so restart running apps to pick up changes.
        NSGlobalDomain.NSUserKeyEquivalents = windowMenuShortcuts;
      };
      # keep desktops in a fixed order, so number N is always the same desktop
      dock.mru-spaces = false;
    };
    # reload symbolic hotkeys without logging out
    activationScripts.postActivation.text = ''
      sudo -u ${config.username} /System/Library/PrivateFrameworks/SystemAdministration.framework/Resources/activateSettings -u
    '';
  };
}
