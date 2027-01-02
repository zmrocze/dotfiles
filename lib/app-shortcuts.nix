# App shortcuts shared by the mac and linux.
#
# Pressing alt + <trigger key> runs the action in the focused app:
#   - linux (xremap, modules/nixos/app-shortcuts.nix): physical left alt
#   - mac (Karabiner, hosts/nemo.nix): physical command (and physical fn, which acts as control)
# Same physical key on both laptops: the one left of space.
#
# Key names follow xremap (linux evdev names, e.g. equal, minus); hosts/nemo.nix translates them
# for Karabiner. On the mac every action is command + the same trigger key, so mac entries only
# list which actions the app supports. Linux entries give the app's own shortcut for each action.
let
  tabs = [
    "newTab"
    "closeTab"
  ];
  zoom = [
    "zoomIn"
    "zoomOut"
    "zoomReset"
  ];
  zoomKeys = {
    zoomIn = "C-equal";
    zoomOut = "C-minus";
    zoomReset = "C-0";
  };
  terminalTabKeys = {
    newTab = "C-Shift-t";
    closeTab = "C-Shift-w";
  };
in
{
  # trigger key -> action
  keys = {
    t = "newTab";
    w = "closeTab";
    l = "addressBar";
    p = "quickOpen";
    equal = "zoomIn";
    minus = "zoomOut";
    "0" = "zoomReset";
  };

  apps = {
    firefox = {
      mac = {
        bundleId = "org.mozilla.firefox";
        actions = tabs ++ zoom ++ [ "addressBar" ];
      };
      linux = {
        class = "firefox";
        keys = zoomKeys // {
          newTab = "C-t";
          closeTab = "C-w";
          addressBar = "C-l";
        };
      };
    };
    ghostty = {
      terminal = true;
      mac = {
        bundleId = "com.mitchellh.ghostty";
        actions = tabs ++ zoom;
      };
      linux = {
        class = "com.mitchellh.ghostty";
        keys = zoomKeys // terminalTabKeys;
      };
    };
    gnomeTerminal = {
      terminal = true;
      linux = {
        class = "org.gnome.Terminal";
        keys = zoomKeys // terminalTabKeys // { zoomIn = "C-Shift-equal"; };
      };
    };
    warp = {
      terminal = true;
      linux = {
        class = "dev.warp.Warp";
        keys = zoomKeys // terminalTabKeys;
      };
    };
    # Mac: without this, ctrl + p / w are VS Code's cursor up / Switch Window. With shift:
    # command palette / close window. Also applies in the integrated terminal (ctrl + w there
    # closes the editor tab instead of deleting a word).
    # Linux: ctrl + p / w already are VS Code's own shortcuts; this adds alt + p / w to match physical
    # command + p / w on the mac.
    vscode = {
      mac = {
        bundleId = "com.microsoft.VSCode";
        actions = [
          "closeTab"
          "quickOpen"
        ];
      };
      linux = {
        class = "Code";
        keys = {
          closeTab = "C-w";
          quickOpen = "C-p";
        };
      };
    };
    appleTerminal = {
      terminal = true;
      mac = {
        bundleId = "com.apple.Terminal";
        actions = tabs ++ zoom;
      };
    };
  };
}
