{
  inputs,
  lib,
  config,
  ...
}:
let
  cfg = config.my.openclaw;
in
{
  imports = [ inputs.nix-openclaw.homeManagerModules.openclaw ];

  options.my.openclaw.enable = lib.mkEnableOption "OpenClaw AI assistant gateway" // {
    default = true;
  };

  config = lib.mkIf cfg.enable {

    programs.openclaw = {
      enable = true;

      # --- Documents: directory containing agent personality files ---
      # AGENTS.md (required), SOUL.md, TOOLS.md, and optionally
      # IDENTITY.md, USER.md, LORE.md, HEARTBEAT.md, PROMPTING-EXAMPLES.md.
      # These shape how the AI behaves and responds.
      documents = ./documents;

      # Drop built-in tools that you already install elsewhere to avoid PATH collisions.
      # more included in openclaw
      excludeTools = [
        "ripgrep"
        "python3"
        # "nodejs"
        # "pnpm"
        "curl"
        "jq"
        "ffmpeg"
        "spotify-player"
      ]; # "git" auto-excluded via programs.git.enable
      # Override the entire built-in toolchain list (see nix-openclaw nix/tools/extended.nix).
      # toolNames = [ "nodejs_22" "pnpm_10" "summarize" ];

      # --- Service (Linux: systemd user service) ---
      # systemd.enable = true;
      # systemd.unitName = "openclaw-gateway";

      # --- macOS (disabled on Linux) ---
      installApp = false;
      launchd.enable = false;

      # --- Reload helper ---
      # reloadScript.enable = false;

      # --- Schema-typed OpenClaw config ---
      config = {
        gateway = {
          # mode = "local";
          # Network bind: "loopback" = localhost only, "lan" = LAN, "auto" = auto-detect.
          bind = "loopback";
          auth = {
            # Auth mode: "none", "token", "password", "trusted-proxy".
            mode = "token";
            # Gateway auth token — set OPENCLAW_GATEWAY_TOKEN env var or provide literal.
            # token = "<OPENCLAW_GATEWAY_TOKEN";
            # Brute-force protection for gateway auth.
            rateLimit = {
              maxAttempts = 5; # failed attempts before lockout
              windowMs = 60000; # sliding window (1 min)
              lockoutMs = 300000; # lockout duration (5 min)
              exemptLoopback = true;
            };
          };
          # Web-based control panel served by the gateway.
          # controlUi.enabled = false;
        };

        channels = {
          telegram = {
            tokenFile = "~/.config/secrets/telegram-bot/openclaw-omen-water-bot.txt";
            # Telegram user IDs allowed to interact (get yours from @userinfobot).
            # allowFrom = [ 12345678 ];
            # Require @mention in all group chats so the bot doesn't respond to every message.
            groups."*".requireMention = true;
            allowFrom = [ "5755338430" ];
          };
          whatsapp = {
            enabled = true;
            dmpolicy = "pairing";
            allowFrom = [ "+48505660863" ]; # Replace with your actual WhatsApp number
          };
        };

        # --- Security: tool execution policy ---
        # Controls which shell commands the AI agent can run.
        tools = {
          exec = {
            # "deny" = no shell access, "allowlist" = only safeBins, "full" = unrestricted.
            security = "allowlist";
            # Binaries the AI may invoke when security = "allowlist".
            # safeBins = [ "curl" "jq" "python3" ];
            # Directories whose binaries are implicitly trusted.
            # safeBinTrustedDirs = [ "/nix/store" ];
            # Max seconds a tool command may run before being killed.
            # timeoutSec = 120;
            # After this many ms a command is backgrounded and the AI continues.
            # backgroundMs = 30000;
            # Where commands execute: "gateway" (host), "sandbox" (container), "node".
            # host = "gateway";
          };
          # Restrict file read/write to the workspace directory only.
          fs.workspaceOnly = true;
        };

        # --- Sandbox: run tool commands inside a Docker container ---
        # mode: "off", "non-main" (sandbox sub-agents only), "all".
        # workspaceAccess: "none", "ro", "rw" — how much the container sees.
        # agents.defaults.sandbox = {
        #   mode = "non-main";
        #   workspaceAccess = "ro";
        #   docker = {
        #     readOnlyRoot = true;
        #     capDrop = [ "ALL" ];
        #     memory = "512m";
        #     pidsLimit = 256;
        #   };
        # };

        # --- Embedded prompt-injection protection ---
        # How to handle project-level settings injected via files:
        # "trusted" = accept as-is, "sanitize" = strip risky directives, "ignore" = skip.
        # agents.defaults.embeddedPi.projectSettingsPolicy = "sanitize";

        # --- Model configuration ---
        # agents.defaults.model = "claude-sonnet-4-20250514";
        # Thinking budget: "off","minimal","low","medium","high","xhigh","adaptive".
        # agents.defaults.thinkingDefault = "medium";
        # Max context window tokens sent to the model.
        # agents.defaults.contextTokens = 200000;
        # Per-request timeout for the model provider.
        # agents.defaults.timeoutSeconds = 300;

        # --- Memory search: vector-indexed recall across conversations ---
        # provider: "local" (SQLite), "openai", "gemini", "voyage", "ollama", etc.
        # agents.defaults.memorySearch = {
        #   enabled = true;
        #   provider = "local";
        # };

        # --- Compaction: summarise old conversation turns to stay within context ---
        # mode: "default" or "safeguard" (validates summary quality before discarding).
        # agents.defaults.compaction = {
        #   mode = "safeguard";
        #   qualityGuard.enabled = true;
        # };

        # --- Environment variables passed to the gateway process ---
        # Values that are file paths are read at runtime (content used, not the path),
        # so secrets never end up in the Nix store.
        # env.vars = {
        #   ANTHROPIC_API_KEY = "/run/agenix/anthropic-api-key";
        # };

        # --- Session management ---
        # idleMinutes: archive a session after this many minutes of inactivity.
        # dmScope: "main" (one global), "per-peer", "per-channel-peer".
        # session = {
        #   idleMinutes = 30;
        #   dmScope = "per-peer";
        # };

        # --- Update policy (disabled in Nix mode) ---
        # update.auto.enabled = false;

        # Max simultaneous model requests across all sessions.
        # agents.defaults.maxConcurrent = 3;

        # Artificial typing delay to feel more human: "off", "natural", "custom".
        # agents.defaults.humanDelay.mode = "off";
      };

      # --- Bundled plugins (from nix-steipete-tools) ---
      # Toggle first-party plugins; Nix installs their CLI tools and wires skills.
      bundledPlugins = {
        # summarize.enable = true;
        # peekaboo.enable = false;    # macOS only
        # poltergeist.enable = false; # macOS only
        # sag.enable = true;
        # camsnap.enable = false;
        # gogcli.enable = true;
        # goplaces.enable = true;     # enabled by default
        bird.enable = false; # macOS only - explicitly disabled due to bird alias removal
        # sonoscli.enable = false;
        # imsg.enable = false;        # macOS only
      };

      # customPlugins = [
      #   { source = "github:openclaw/nix-steipete-tools?dir=tools/camsnap"; }
      #   { source = "github:openclaw/nix-steipete-tools?dir=tools/summarize"; }
      #   { source = "github:openclaw/nix-steipete-tools?dir=tools/gogcli"; }

      #   # You can also point to your own custom flakes:
      #   # { source = "github:your-username/your-custom-plugin"; }
      #   # { source = "path:/home/user/code/my-local-plugin"; }
      # ];

      # --- Custom / community plugins ---
      # source: flake URI (github:owner/repo or path:/local/checkout).
      # config.env: paths to secret/auth files the plugin reads at runtime.
      # config.settings: typed prefs rendered to config.json in the plugin stateDir.
      # customPlugins = [
      #   { source = "github:owner/repo-name"; }
      #   {
      #     source = "github:owner/plugin-with-config";
      #     config = {
      #       env = { PLUGIN_AUTH_FILE = "/run/agenix/plugin-auth"; };
      #       settings = { key = "value"; };
      #     };
      #   }
      # ];

      # --- Instance configuration ---
      instances.default = {
        # enable = true;
        # stateDir = "~/.openclaw";
        # workspaceDir = "~/.openclaw/workspace";
        # gatewayPort = 18789;
        # systemd.enable = true;
        launchd.enable = false;
      };
    };

  }; # config
}
