# MacBook, Apple Silicon (M2 Pro)
{
  config,
  lib,
  mypkgs,
  ...
}:
let
  # Physical option + space: true = Spotlight on the main display via Hammerspoon,
  # false = plain command + space (Spotlight on the active display).
  # Needs Hammerspoon to have Accessibility, which on this managed Mac only IT can grant.
  spotlightViaHammerspoon = false;

  # Karabiner simple modification: physical key `from` behaves as `to`.
  # Simple modifications run before complex ones, so complex rules below see the remapped keys
  # (e.g. physical fn already is control there).
  remap = from: to: {
    from.key_code = from;
    to = [ { key_code = to; } ];
  };

  # App shortcuts (new/close tab, address bar, zoom), shared with linux: ../lib/app-shortcuts.nix
  appShortcuts = import ../lib/app-shortcuts.nix;
  macApps = lib.filter (app: app ? mac) (lib.attrValues appShortcuts.apps);
  bundleIdRegex = app: "^${lib.escapeRegex app.mac.bundleId}$";
  appsWithAction =
    action: map bundleIdRegex (lib.filter (app: lib.elem action app.mac.actions) macApps);
  terminalBundleIds = map bundleIdRegex (lib.filter (app: app.terminal or false) macApps);
  # xremap key names -> Karabiner key names
  karabinerKey =
    key:
    {
      equal = "equal_sign";
      minus = "hyphen";
    }
    .${key} or key;
  # Karabiner complex manipulator: `modifier` + key -> command + key, only in apps that support the action.
  appShortcut = modifier: key: action: {
    type = "basic";
    from = {
      key_code = karabinerKey key;
      modifiers = {
        mandatory = [ modifier ];
        optional = [ "shift" ];
      };
    };
    to = [
      {
        key_code = karabinerKey key;
        modifiers = [ "left_command" ];
      }
    ];
    conditions = [
      {
        type = "frontmost_application_if";
        bundle_identifiers = appsWithAction action;
      }
    ];
  };
  appShortcutManipulators = modifier: lib.mapAttrsToList (appShortcut modifier) appShortcuts.keys;

  # Remaps (physical key -> behaves as):
  #   fn <-> left control
  #   left option <-> left command
  #   right option <-> right command
  #   ` ~ key <-> § key (grave_accent_and_tilde <-> non_us_backslash)
  # Physical left option (= command after remap): pressed and released alone within 250ms
  # opens Mission Control on release. With another key, or held longer, it's a plain command
  # (physical option + space = command + space = Spotlight).
  # Physical command key (= option after remap), exceptions:
  #   + 1..9 -> command + N (go to tab N); + tab -> command + tab (app switcher, stays open while held)
  # Physical option key (= command after remap), exception:
  #   + 1..9 -> ctrl + option + command + N (switch to desktop N, see below)
  # macOS "Switch to Desktop N" shortcuts (symbolic hotkey ids 118..126 = Desktop 1..9),
  # bound to ctrl + option + command + N, which Karabiner sends for physical option + N.
  # (Not command + N, which physical command + N sends to apps for tab N.)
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
  ctrlOptionCommandMask = 262144 + 524288 + 1048576;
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
            ctrlOptionCommandMask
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

  # "Select the previous / next input source": [ space-ascii space-keycode modifier-mask ], disabled.
  # Physical fn acts as control, so fn + space (= ctrl + space) switches PL <-> US, easily hit by accident.
  # Switch the language from the menu bar instead.
  disabledInputSourceHotKeys =
    let
      off = mask: {
        enabled = false;
        value = {
          type = "standard";
          parameters = [
            32
            49
            mask
          ];
        };
      };
    in
    {
      "60" = off 262144; # ctrl + space
      "61" = off 786432; # ctrl + option + space
    };

  karabinerConfig = {
    profiles = [
      {
        name = "Default";
        selected = true;
        virtual_hid_keyboard.keyboard_type_v2 = "ansi";
        devices = [
          {
            # Logitech USB receiver (046d:c534): reverse the mouse wheel only. The macOS "natural
            # scrolling" setting would flip the trackpad too.
            identifiers = {
              is_pointing_device = true;
              vendor_id = 1133;
              product_id = 50484;
            };
            # Karabiner leaves pointing devices alone unless told otherwise
            ignore = false;
            mouse_flip_vertical_wheel = true;
          }
        ];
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
            # left_command here is the physical left option (after the simple modifications).
            # Tapped alone: Mission Control (overview of spaces). Spotlight stays on command + space.
            description = "nemo: tap left command alone -> Mission Control";
            manipulators = [
              {
                type = "basic";
                from = {
                  key_code = "left_command";
                  modifiers.optional = [ "any" ];
                };
                to = [ { key_code = "left_command"; } ];
                to_if_alone = [ { key_code = "mission_control"; } ];
                parameters."basic.to_if_alone_timeout_milliseconds" = 250;
              }
            ];
          }
          {
            # control here is the physical fn key, option the physical command key
            # (after the simple modifications). Both + t / w / l / p / = / - / 0 -> command + same key:
            # new tab, close tab, address bar, quick open, zoom in / out / reset (see ../lib/app-shortcuts.nix).
            # Physical command is the same key as alt on the linux laptop (left of space).
            description = "nemo: ctrl/option + t/w/l/p/=/-/0 -> command + same key (tabs, address bar, quick open, zoom)";
            manipulators = appShortcutManipulators "control" ++ appShortcutManipulators "option";
          }
          {
            # command here is the physical option key (after the simple modifications).
            # Sends macOS's built-in window shortcuts (Window > Move & Resize);
            # custom menu shortcuts (NSUserKeyEquivalents) are ignored for those menu items.
            #   command + left/right -> fn + ctrl + left/right: tile to left/right half
            #   command + up         -> fn + ctrl + f: Fill (maximize; not full screen, so the window
            #                           stays on its numbered desktop and can still be tiled)
            #   command + down       -> fn + ctrl + r: Return to Previous Size
            # With shift held these don't apply (command+shift+arrows select text).
            description = "nemo: command+left/right tile window, command+up fill, command+down restore";
            manipulators =
              let
                cmdKey = from: to: modifiers: {
                  type = "basic";
                  from = {
                    key_code = from;
                    modifiers.mandatory = [ "command" ];
                  };
                  to = [
                    {
                      key_code = to;
                      inherit modifiers;
                    }
                  ];
                };
                fnCtrl = [
                  "fn"
                  "left_control"
                ];
              in
              [
                (cmdKey "left_arrow" "left_arrow" fnCtrl)
                (cmdKey "right_arrow" "right_arrow" fnCtrl)
                (cmdKey "up_arrow" "f" fnCtrl)
                (cmdKey "down_arrow" "r" fnCtrl)
              ];
          }
          {
            # Here option is the physical command key and command the physical option key
            # (after the simple modifications).
            #   option + tab  -> command + tab: the held option key itself turns into command once
            #                   tab is pressed, so the app switcher stays open and cycles
            #                   (remapping only the tab press would release command on tab-up), see
            #                   https://karabiner-elements.pqrs.org/docs/json/complex-modifications-manipulator-definition/to-if-other-key-pressed/
            #   option + N    -> command + N (go to tab N)
            #   command + N   -> ctrl + option + command + N (switch to desktop N, see switchToDesktopHotKeys)
            # With shift held the digit rules don't apply (e.g. command+shift+3/4/5 screenshots).
            description = "nemo: command+tab apps, command+N tab N, option+N desktop N (physical keys)";
            manipulators =
              let
                optionBecomesCommandOnTab = option: command: {
                  type = "basic";
                  from = {
                    key_code = option;
                    modifiers.optional = [ "any" ];
                  };
                  to = [ { key_code = option; } ];
                  to_if_other_key_pressed = [
                    {
                      other_keys = [
                        {
                          key_code = "tab";
                          modifiers.optional = [ "any" ];
                        }
                      ];
                      to = [ { key_code = command; } ];
                    }
                  ];
                };
                digit = fromModifier: toModifiers: n: {
                  type = "basic";
                  from = {
                    key_code = toString n;
                    modifiers.mandatory = [ fromModifier ];
                  };
                  to = [
                    {
                      key_code = toString n;
                      modifiers = toModifiers;
                    }
                  ];
                };
                digits = f: builtins.genList (i: f (i + 1)) 9;
              in
              [
                (optionBecomesCommandOnTab "left_option" "left_command")
                (optionBecomesCommandOnTab "right_option" "right_command")
              ]
              ++ digits (digit "option" [ "left_command" ])
              ++ digits (
                digit "command" [
                  "left_control"
                  "left_option"
                  "left_command"
                ]
              );
          }
          {
            # option here is the physical command key (after the simple modifications).
            # Browsers: option + left/right -> command + [ / ]: back / forward, but only when no
            # text field is focused (there option + left/right stays a word jump).
            # Needs Karabiner-Core-Service to have Accessibility (it reports the focused element as
            # accessibility.focused_ui_element.role_string). Only the listed non-text roles
            # navigate, so an unknown or unreported element falls back to the plain word jump.
            # Check roles in EventViewer > Variables. With shift held this doesn't apply (word select).
            description = "nemo: option+left/right -> back/forward in browsers, outside text fields";
            manipulators =
              let
                browserBundleIds = [
                  "^org\\.mozilla\\.firefox$"
                  "^com\\.apple\\.Safari$"
                  "^com\\.google\\.Chrome$"
                ];
                nonTextRoles = [
                  "AXWebArea" # page itself focused (clicked on the page, or just loaded)
                  "AXLink"
                  "AXButton"
                  "AXImage"
                  "AXStaticText"
                  "AXHeading"
                  "AXGroup"
                  "AXList"
                  "AXCheckBox"
                  "AXRadioButton"
                ];
                navigate = arrow: bracket: role: {
                  type = "basic";
                  from = {
                    key_code = arrow;
                    modifiers.mandatory = [ "option" ];
                  };
                  to = [
                    {
                      key_code = bracket;
                      modifiers = [ "left_command" ];
                    }
                  ];
                  conditions = [
                    {
                      type = "frontmost_application_if";
                      bundle_identifiers = browserBundleIds;
                    }
                    {
                      type = "variable_if";
                      name = "accessibility.focused_ui_element.role_string";
                      value = role;
                    }
                  ];
                };
              in
              map (navigate "left_arrow" "open_bracket") nonTextRoles
              ++ map (navigate "right_arrow" "close_bracket") nonTextRoles;
          }
          {
            # control here is the physical fn key (after the simple modifications).
            # macOS text fields jump to line start/end on ctrl + left/right; the word jump is
            # option + left/right. Terminals are left alone: zsh binds ctrl + arrows to word jumps
            # (home-manager/zsh/zshrc). shift is kept, so ctrl+shift+arrows selects by word.
            description = "nemo: ctrl(+shift)+left/right -> one word left/right (+select), except terminals";
            manipulators =
              map
                (arrow: {
                  type = "basic";
                  from = {
                    key_code = arrow;
                    modifiers = {
                      mandatory = [ "control" ];
                      optional = [ "shift" ];
                    };
                  };
                  to = [
                    {
                      key_code = arrow;
                      modifiers = [ "left_option" ];
                    }
                  ];
                  conditions = [
                    {
                      type = "frontmost_application_unless";
                      bundle_identifiers = terminalBundleIds;
                    }
                  ];
                })
                [
                  "left_arrow"
                  "right_arrow"
                ];
          }
          {
            # control here is the physical fn key (after the simple modifications).
            # Linux-style copy / cut / paste, on top of the mac ones (physical option + c/x/v):
            #   ctrl + c / x / v     -> command + c / x / v, except in terminals
            #   ctrl + shift + c / v -> command + c / v, in terminals (plain ctrl + c stays interrupt)
            description = "nemo: ctrl+c/x/v copy/cut/paste (terminals: ctrl+shift+c/v)";
            manipulators =
              let
                toCmd = mandatory: conditionType: key: {
                  type = "basic";
                  from = {
                    key_code = key;
                    modifiers.mandatory = mandatory;
                  };
                  to = [
                    {
                      key_code = key;
                      modifiers = [ "left_command" ];
                    }
                  ];
                  conditions = [
                    {
                      type = conditionType;
                      bundle_identifiers = terminalBundleIds;
                    }
                  ];
                };
              in
              map (toCmd [ "control" ] "frontmost_application_unless") [
                "c"
                "x"
                "v"
              ]
              ++ map (toCmd [ "control" "shift" ] "frontmost_application_if") [
                "c"
                "v"
              ];
          }
          {
            # fn here is the physical control key (after the simple modifications).
            # macOS turns fn+arrows into home/end, which scroll instead of moving the cursor
            # (and command+left/right is taken by window tiling), so instead:
            #   fn + left/right         -> ctrl+a / ctrl+e (line start/end in Cocoa text fields and zsh)
            #                              Ghostty: home / end instead. zsh binds both, but in micro
            #                              ctrl+a / ctrl+e are select all / command bar
            #   fn + shift + left/right -> Ghostty: shift+home / shift+end (select in zsh and micro)
            #                           -> other terminals: ctrl+x ctrl+a / ctrl+x ctrl+e
            #                              (zsh select-beginning/end-of-line, see home-manager/zsh/zshrc)
            #                           -> other apps: command+shift+left/right (Cocoa select to line start/end)
            description = "nemo: fn(+shift)+left/right -> line start/end (+select)";
            manipulators =
              let
                fnArrow = arrow: mandatory: to: conditions: {
                  type = "basic";
                  from = {
                    key_code = arrow;
                    modifiers.mandatory = mandatory;
                  };
                  inherit to conditions;
                };
                ctrl = key: {
                  key_code = key;
                  modifiers = [ "left_control" ];
                };
                cmdShift = key: {
                  key_code = key;
                  modifiers = [
                    "left_command"
                    "left_shift"
                  ];
                };
                inTerminal = [
                  {
                    type = "frontmost_application_if";
                    bundle_identifiers = terminalBundleIds;
                  }
                ];
                # Not for Apple Terminal: there home / end scroll the window.
                inGhostty = [
                  {
                    type = "frontmost_application_if";
                    bundle_identifiers = [ (bundleIdRegex appShortcuts.apps.ghostty) ];
                  }
                ];
                plain = key: { key_code = key; };
                shift = key: {
                  key_code = key;
                  modifiers = [ "left_shift" ];
                };
                select = [
                  "fn"
                  "shift"
                ];
              in
              [
                # Ghostty, then terminal rules first: the first matching manipulator wins
                (fnArrow "left_arrow" select [ (shift "home") ] inGhostty)
                (fnArrow "right_arrow" select [ (shift "end") ] inGhostty)
                (fnArrow "left_arrow" [ "fn" ] [ (plain "home") ] inGhostty)
                (fnArrow "right_arrow" [ "fn" ] [ (plain "end") ] inGhostty)
                (fnArrow "left_arrow" select [ (ctrl "x") (ctrl "a") ] inTerminal)
                (fnArrow "right_arrow" select [ (ctrl "x") (ctrl "e") ] inTerminal)
                (fnArrow "left_arrow" select [ (cmdShift "left_arrow") ] [ ])
                (fnArrow "right_arrow" select [ (cmdShift "right_arrow") ] [ ])
                (fnArrow "left_arrow" [ "fn" ] [ (ctrl "a") ] [ ])
                (fnArrow "right_arrow" [ "fn" ] [ (ctrl "e") ] [ ])
              ];
          }
        ]
        ++ lib.optional spotlightViaHammerspoon {
          # command here is the physical option key (after the simple modifications).
          # Hammerspoon (./nemo-hammerspoon.lua) binds ctrl+option+command+space: it focuses the
          # main display and then opens Spotlight there with command + space.
          description = "nemo: command+space -> Spotlight on the main display (via Hammerspoon)";
          manipulators = [
            {
              type = "basic";
              from = {
                key_code = "spacebar";
                modifiers.mandatory = [ "command" ];
              };
              to = [
                {
                  key_code = "spacebar";
                  modifiers = [
                    "left_control"
                    "left_option"
                    "left_command"
                  ];
                }
              ];
            }
          ];
        };
      }
    ];
  };

  # micro: same line editing keys as macOS text fields (as remapped by Karabiner above).
  # Linux needs none of this, there micro already moves by word on ctrl + arrows.
  # Already matching by default: option + arrows (word), option + backspace, end, shift + end.
  # Physical keys: ctrl = fn, home/end = control + left/right, option = command, command = option.
  microLineKeys = {
    # micro's mac defaults go to the line start / end here
    CtrlLeft = "WordLeft";
    CtrlRight = "WordRight";
    CtrlShiftLeft = "SelectWordLeft";
    CtrlShiftRight = "SelectWordRight";
    # the real line start, not the first non-blank character
    Home = "StartOfLine";
    ShiftHome = "SelectToStartOfLine";
    # option + forward delete
    AltDelete = "DeleteWordRight";
    # command + backspace: Ghostty sends ctrl + u for it (micro's default there: record a macro)
    "Ctrl-u" = "lua:initlua.deleteToLineStart";
    # command + shift + left / right: the raw sequences Ghostty sends, micro has no name for them
    "${esc}[1;10D" = "SelectToStartOfLine";
    "${esc}[1;10C" = "SelectToEndOfLine";
  };
  # micro has no built-in action for this. Like in macOS text fields, deletes just the selection
  # if there is one, and joins with the previous line at the line start.
  microInitLua = ''
    function deleteToLineStart(bp)
      if not bp.Cursor:HasSelection() then
        bp:SelectToStartOfLine()
      end
      bp:Backspace()
      return true
    end
  '';
  esc = builtins.fromJSON ''"\u001b"'';
in
{
  imports = [
    ../modules/darwin/general.nix
    ../modules/darwin/packages.nix
    ../modules/darwin/ca-bundle.nix
    ./nemo-screen.nix
  ];
  username = "zwierzy";
  hostname = "nemo";
  nixpkgs.pkgs = mypkgs;
  nixpkgs.hostPlatform = "aarch64-darwin";

  # Keyboard remapping is done by Karabiner-Elements (config above).
  # A hidutil mapping (system.keyboard.userKeyMapping) would conflict with it.
  # After first install: open Karabiner-Elements once and approve the driver extension
  # and Input Monitoring in System Settings.
  # Hammerspoon: new windows open on the main display, Spotlight opens on the main display
  # (see ./nemo-hammerspoon.lua). After first install: open Hammerspoon once and grant it
  # Accessibility in System Settings.
  homebrew.casks = [
    "karabiner-elements"
    "hammerspoon"
  ];
  home-manager.users.${config.username} =
    { lib, ... }:
    {
      home.file.".hammerspoon/init.lua".source = ./nemo-hammerspoon.lua;
      xdg.configFile."micro/bindings.json" = {
        # top level = the text, command = the command / search bar at the bottom
        text = builtins.toJSON (
          microLineKeys
          // {
            # start / stop recording a macro, moved from ctrl + u (see microLineKeys); ctrl + j plays it.
            # Not on option + letter: with the Polish layout that types a character.
            CtrlRightSq = "ToggleMacro"; # ctrl + ]
            command = microLineKeys;
          }
        );
        force = true; # replaces the empty {} micro creates on first start
      };
      xdg.configFile."micro/init.lua".text = microInitLua;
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
    # no sound when the MacBook powers on
    startup.chime = false;
    defaults = {
      # Mouse tracking speed (the trackpad has its own setting). macOS default is 0.6875,
      # the System Settings slider goes from 0 to 3.
      ".GlobalPreferences"."com.apple.mouse.scaling" = 1.9;
      CustomUserPreferences = {
        # Global shortcuts: ctrl + option + command + 1..9 switches to Desktop (Space) 1..9
        # (sent by Karabiner for physical option + 1..9).
        # A desktop's shortcut only works once that desktop exists (add them in Mission Control).
        # Also disables "Move left/right a space" (ids 79..82, ctrl (+shift) + left/right arrow),
        # so ctrl+arrows reach the terminal for word movement (see home-manager/zsh/zshrc).
        # Also disables the input source shortcuts (ids 60, 61), see disabledInputSourceHotKeys.
        "com.apple.symbolichotkeys".AppleSymbolicHotKeys =
          switchToDesktopHotKeys // disabledSpaceArrowHotKeys // disabledInputSourceHotKeys;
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
