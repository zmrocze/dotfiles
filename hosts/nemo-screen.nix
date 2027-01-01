# Shell commands for the screen on nemo:
#   stayup    - keep the screen on until 30 minutes after the last keyboard / mouse activity
#   lightsout - end stayup, turn the screen black now and lock it a minute later, unless there
#               was activity in that minute
# The company profile (screen off after 5 minutes, password 5 minutes later) isn't changed: stayup
# holds it off with caffeinate only while it runs. Never start stayup automatically / at login.
{ config, pkgs, ... }:
let
  stayupMinutes = 30;
  lockAfterSeconds = 60;

  # Seconds since the last input. Only the idle time, not what was typed. Prints nothing on failure.
  idleSeconds = ''
    idle_seconds() {
      /usr/sbin/ioreg -r -d 1 -k HIDIdleTime |
        /usr/bin/awk '/"HIDIdleTime"/ && !seen { printf "%d\n", $NF / 1e9; seen = 1 }'
    }
  '';

  # The workers run in the background. They are found by name, so there is at most one of each.
  stop = worker: ''/usr/bin/pkill -U "$(/usr/bin/id -u)" -f '/bin/${worker}$' || true'';
  start = worker: "/usr/bin/nohup ${worker}/bin/${worker.name} >/dev/null 2>&1 </dev/null &";

  stayupWorker = pkgs.writeShellApplication {
    name = "stayup-worker";
    text = ''
      ${idleSeconds}
      # released when this script ends, however it ends
      /usr/bin/caffeinate -d -w $$ &
      last=$(/bin/date +%s)
      while true; do
        /bin/sleep 10
        now=$(/bin/date +%s)
        # the Mac was asleep (e.g. lid closed): don't carry on after it wakes up
        if ((now - last > 60)); then exit; fi
        last=$now
        idle=$(idle_seconds)
        if ((''${idle:-999999} >= ${toString (stayupMinutes * 60)})); then exit; fi
      done
    '';
  };

  lightsoutWorker = pkgs.writeShellApplication {
    name = "lightsout-worker";
    text = ''
      ${idleSeconds}
      # no system sleep before the lock
      /usr/bin/caffeinate -i -w $$ &
      start=$(/bin/date +%s)
      while true; do
        /bin/sleep 1
        elapsed=$(($(/bin/date +%s) - start))
        # checked before activity, so waking up a Mac that slept through the minute still locks it
        if ((elapsed >= ${toString lockAfterSeconds})); then break; fi
        idle=$(idle_seconds)
        # input later than 3 seconds after the start (before that it's the enter key of the command)
        if ((''${idle:-999999} < elapsed - 3)); then exit; fi
      done
      # Same call as Hammerspoon's hs.caffeinate.lockScreen(). Locks at once, needs no permissions.
      /usr/bin/osascript -l JavaScript -e '
        $.NSBundle.bundleWithPath("/System/Library/PrivateFrameworks/login.framework").load;
        ObjC.bindFunction("SACLockScreenImmediate", ["int", []]);
        $.SACLockScreenImmediate();
      '
    '';
  };

  stayup = pkgs.writeShellApplication {
    name = "stayup";
    text = ''
      ${stop "stayup-worker"}
      ${start stayupWorker}
      echo "Screen stays on until ${toString stayupMinutes} minutes after your last activity. End it with lightsout."
    '';
  };

  lightsout = pkgs.writeShellApplication {
    name = "lightsout";
    text = ''
      ${stop "stayup-worker"}
      ${stop "lightsout-worker"}
      ${start lightsoutWorker}
      # let go of the enter key first, or it wakes the screen again
      /bin/sleep 0.5
      /usr/bin/pmset displaysleepnow
    '';
  };
in
{
  home-manager.users.${config.username}.home.packages = [
    stayup
    lightsout
  ];
}
