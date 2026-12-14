# OpenClaw on macOS: own minimal config, deliberately not shared with ./openclaw (omen's gateway,
# which owns the telegram/whatsapp channels).
{ inputs, ... }:
{
  imports = [ inputs.nix-openclaw.homeManagerModules.openclaw ];

  programs.openclaw = {
    enable = true;

    # Drop built-in tools already installed via modules/darwin/packages.nix to avoid PATH collisions.
    excludeTools = [
      "ripgrep"
      "curl"
      "jq"
    ]; # "git" auto-excluded via programs.git.enable

    # --- macOS ---
    installApp = true; # OpenClaw.app
    launchd.enable = true; # gateway as a launchd agent

    config = {
      gateway = {
        bind = "loopback";
        auth = {
          mode = "token";
          rateLimit = {
            maxAttempts = 5;
            windowMs = 60000;
            lockoutMs = 300000;
            exemptLoopback = true;
          };
        };
      };

      # no channels: omen's gateway owns the telegram/whatsapp bots

      tools = {
        exec.security = "allowlist";
        fs.workspaceOnly = true;
      };
    };

    # Declared explicitly: nix-openclaw's implicit default instance lacks `appDefaults.nixMode`
    # and fails to evaluate on darwin.
    instances.default.launchd.enable = true;
  };
}
