# App shortcuts on alt (new/close tab, address bar, zoom), shared with the mac: ../../lib/app-shortcuts.nix
# Runs xremap as a user service. On GNOME Wayland xremap learns the focused app from the
# "xremap" GNOME Shell extension (enabled in home-manager/gnome/dconf.nix).
{
  config,
  lib,
  pkgs,
  ...
}:
let
  appShortcuts = import ../../lib/app-shortcuts.nix;
  linuxApps = lib.filterAttrs (_: app: app ? linux) appShortcuts.apps;

  # left alt + trigger key -> the app's own shortcut, for the actions the app has.
  # Left only: a plain "Alt-" also matches right alt (AltGr), which types polish letters (AltGr + l = ł).
  remapFor =
    app:
    lib.concatMapAttrs (
      key: action:
      lib.optionalAttrs (app.linux.keys ? ${action}) { "Alt_L-${key}" = app.linux.keys.${action}; }
    ) appShortcuts.keys;

  xremapConfig = {
    keymap = lib.mapAttrsToList (name: app: {
      inherit name;
      application.only = [ app.linux.class ];
      remap = remapFor app;
    }) linuxApps;
  };
  # JSON is valid YAML
  configFile = pkgs.writeText "xremap.yml" (builtins.toJSON xremapConfig);
in
{
  # xremap reads keyboards from /dev/input (input group) and types through /dev/uinput (uinput group).
  # Note: the input group lets any of the user's processes read keyboard input.
  hardware.uinput.enable = true;
  users.users.${config.username}.extraGroups = [
    "input"
    "uinput"
  ];

  environment.systemPackages = [ pkgs.gnomeExtensions.xremap ];

  systemd.user.services.xremap = {
    description = "xremap: alt app shortcuts (lib/app-shortcuts.nix)";
    wantedBy = [ "graphical-session.target" ];
    partOf = [ "graphical-session.target" ];
    after = [ "graphical-session.target" ];
    serviceConfig = {
      ExecStart = "${lib.getExe pkgs.xremap.gnome} --watch=device ${configFile}";
      Restart = "on-failure";
      RestartSec = 2;
    };
  };
}
