# Unified authentication lifecycle for Antigravity CLI and Desktop App.
# Plain-English summary:
# - In default `"oauth"` mode, both App and CLI share rotating Google OAuth tokens stored in
#   GNOME Keyring (`org.freedesktop.secrets`, `service=gemini`, `username=antigravity` per
#   `zalando/go-keyring`). Because OAuth access tokens rotate every ~60m, static read-only symlinks
#   break refresh; instead, `antigravity-keyring-seed.service` seeds the keyring from agenix ONLY
#   when no live token exists yet, and `agy-auth` handles health checks, seeding, and agenix export.
# - Also supports 100% declarative `"gemini-api-key"` (CLI/SDK) and `"adc"` (App + CLI) modes.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.antigravity;
  inherit (cfg) auth;

  # Helper CLI for non-secret auth diagnostics, idempotent keyring seeding, and agenix export.
  agyAuth = pkgs.writeShellApplication {
    name = "agy-auth";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.dbus
      pkgs.gnugrep
      pkgs.jq
      pkgs.libsecret
      pkgs.systemd
    ];
    text = ''
            set -euo pipefail

            AUTH_MODE=${lib.escapeShellArg auth.mode}
            OAUTH_AGE_PATH=${lib.escapeShellArg auth.agenixPaths.oauthToken}
            GEMINI_KEY_PATH=${lib.escapeShellArg auth.agenixPaths.geminiApiKey}
            ADC_AGE_PATH=${lib.escapeShellArg auth.agenixPaths.adc}
            PLUGIN_SECRETS_AGE_PATH=${lib.escapeShellArg auth.agenixPaths.pluginSecrets}
            KEYRING_SERVICE="gemini"
            KEYRING_USER="antigravity"
            KEYRING_LABEL="Password for 'antigravity' on 'gemini'"
            EXPORT_TMPDIR=""

            cleanup_export_tmpdir() {
              if [ -n "$EXPORT_TMPDIR" ] && [ -d "$EXPORT_TMPDIR" ]; then
                rm -rf -- "$EXPORT_TMPDIR"
              fi
              EXPORT_TMPDIR=""
            }

            has_keyring_token() {
              secret-tool lookup service "$KEYRING_SERVICE" username "$KEYRING_USER" >/dev/null 2>&1
            }

            cmd_status() {
              echo "Antigravity auth status (no secrets printed)"
              echo "  configured mode:      $AUTH_MODE"
              echo "  auto-update disabled: ''${AGY_CLI_DISABLE_AUTO_UPDATE:-unset}"
              echo "  auto-compact target:  ''${AGY_CLI_AUTO_COMPACT_OVERRIDE:-unset}"

              if command -v agy >/dev/null 2>&1; then
                echo "  agy binary:           $(command -v agy) ($(agy --version 2>/dev/null || echo 'unknown'))"
              else
                echo "  agy binary:           MISSING"
              fi

              if dbus-send --session --dest=org.freedesktop.DBus --type=method_call --print-reply \
                /org/freedesktop/DBus org.freedesktop.DBus.NameHasOwner string:org.freedesktop.secrets \
                2>/dev/null | grep -q "boolean true"; then
                echo "  secret-service dbus:  active (org.freedesktop.secrets)"
                if has_keyring_token; then
                  echo "  keyring oauth token:  present (service=$KEYRING_SERVICE, username=$KEYRING_USER)"
                else
                  echo "  keyring oauth token:  missing (run 'agy-auth seed' or 'agy-auth login')"
                fi
              else
                echo "  secret-service dbus:  UNAVAILABLE (check gnome-keyring-daemon)"
              fi

              if [ -r "$OAUTH_AGE_PATH" ]; then
                echo "  agenix oauth seed:    readable ($OAUTH_AGE_PATH)"
              else
                echo "  agenix oauth seed:    not present ($OAUTH_AGE_PATH)"
              fi

              if [ -n "''${GEMINI_API_KEY:-}" ]; then
                echo "  GEMINI_API_KEY env:   set (redacted)"
              elif [ -r "$GEMINI_KEY_PATH" ]; then
                echo "  GEMINI_API_KEY env:   unset (agenix file readable at $GEMINI_KEY_PATH)"
              else
                echo "  GEMINI_API_KEY env:   unset"
              fi

              echo "  AGY_ADC_AUTH:         ''${AGY_ADC_AUTH:-unset}"
              if [ -n "''${GOOGLE_APPLICATION_CREDENTIALS:-}" ]; then
                if [ -r "$GOOGLE_APPLICATION_CREDENTIALS" ]; then
                  echo "  ADC credentials file: readable ($GOOGLE_APPLICATION_CREDENTIALS)"
                else
                  echo "  ADC credentials file: NOT READABLE ($GOOGLE_APPLICATION_CREDENTIALS)"
                fi
              elif [ -r "$ADC_AGE_PATH" ]; then
                echo "  ADC credentials file: agenix file present at $ADC_AGE_PATH (not active in mode=$AUTH_MODE)"
              else
                echo "  ADC credentials file: not configured"
              fi

              if [ -r "$PLUGIN_SECRETS_AGE_PATH" ]; then
                echo "  plugin secrets age:   readable ($PLUGIN_SECRETS_AGE_PATH)"
              else
                echo "  plugin secrets age:   not present ($PLUGIN_SECRETS_AGE_PATH)"
              fi
            }

            cmd_seed() {
              local force=0
              if [ "''${1:-}" = "--force" ]; then
                force=1
              fi

              if [ ! -r "$OAUTH_AGE_PATH" ]; then
                echo "agy-auth: no readable agenix seed at $OAUTH_AGE_PATH; skipping." >&2
                return 0
              fi

              if [ "$force" -eq 0 ] && has_keyring_token; then
                echo "agy-auth: keyring already contains an Antigravity OAuth token (use --force to overwrite)."
                return 0
              fi

              local raw payload
              raw="$(tr -d '\r\n' < "$OAUTH_AGE_PATH")"
              if [ -z "$raw" ]; then
                echo "agy-auth: $OAUTH_AGE_PATH is empty; refusing to seed." >&2
                return 1
              fi

              # zalando/go-keyring encodes multi-line/JSON payloads with a `go-keyring-base64:` prefix.
              if [[ "$raw" == go-keyring-base64:* ]]; then
                payload="$raw"
              else
                payload="go-keyring-base64:$(base64 -w0 < "$OAUTH_AGE_PATH")"
              fi

              printf '%s' "$payload" | secret-tool store \
                --label="$KEYRING_LABEL" \
                service "$KEYRING_SERVICE" \
                username "$KEYRING_USER"
              echo "agy-auth: seeded GNOME Keyring ($KEYRING_SERVICE/$KEYRING_USER) from $OAUTH_AGE_PATH."
            }

            cmd_export_age() {
              local target="''${1:-secrets/antigravity-oauth-token.age}"
              if ! command -v agenix >/dev/null 2>&1; then
                echo "agy-auth: 'agenix' is not in PATH." >&2
                return 1
              fi
              if [ ! -f "secrets.nix" ]; then
                echo "agy-auth: run this from your nix-dots repo root (where secrets.nix lives)." >&2
                return 1
              fi
              if ! has_keyring_token; then
                echo "agy-auth: no token found in GNOME Keyring ($KEYRING_SERVICE/$KEYRING_USER). Sign in first with 'agy-auth login'." >&2
                return 1
              fi

              # Use RAM-backed tmpfs (/dev/shm) with 0600 permissions so the token never touches disk.
              local token_file writer_script
              EXPORT_TMPDIR="$(mktemp -d /dev/shm/agy-auth-export.XXXXXX)"
              chmod 0700 "$EXPORT_TMPDIR"
              trap 'cleanup_export_tmpdir; trap - INT TERM' RETURN
              trap cleanup_export_tmpdir EXIT
              trap 'cleanup_export_tmpdir; exit 130' INT
              trap 'cleanup_export_tmpdir; exit 143' TERM
              token_file="$EXPORT_TMPDIR/token"
              writer_script="$EXPORT_TMPDIR/editor.sh"
              umask 077
              secret-tool lookup service "$KEYRING_SERVICE" username "$KEYRING_USER" > "$token_file"
              cat > "$writer_script" <<'EDITOR_EOF'
      #!/usr/bin/env bash
      set -euo pipefail
      cp "$AGY_EXPORT_TOKEN_FILE" "$1"
      EDITOR_EOF
              chmod 0700 "$writer_script"
              AGY_EXPORT_TOKEN_FILE="$token_file" EDITOR="$writer_script" agenix -e "$target"
              echo "agy-auth: encrypted keyring OAuth token into $target."
            }

            cmd_login() {
              if ! command -v agy >/dev/null 2>&1; then
                echo "agy-auth: 'agy' is not in PATH." >&2
                return 1
              fi
              exec agy /login
            }

            case "''${1:-status}" in
              status) cmd_status ;;
              seed) shift; cmd_seed "$@" ;;
              export-age) shift; cmd_export_age "$@" ;;
              login) cmd_login ;;
              -h|--help|help)
                cat <<'HELP'
      Usage: agy-auth <command>

      Commands:
        status                 Inspect Antigravity auth/keyring/agenix health (never prints secrets)
        seed [--force]         Seed GNOME Keyring from /run/agenix/antigravity-oauth-token if absent
        export-age [file.age]  Encrypt live keyring OAuth token into secrets/antigravity-oauth-token.age
        login                  Launch interactive Antigravity OAuth login (`agy /login`)
      HELP
                ;;
              *)
                echo "Unknown subcommand: $1 (try 'agy-auth --help')" >&2
                exit 2
                ;;
            esac
    '';
  };

  geminiApiKeyEnvScript = pkgs.writeShellScript "antigravity-load-gemini-api-key" ''
    set -euo pipefail
    key_file=${lib.escapeShellArg auth.agenixPaths.geminiApiKey}
    if [ -r "$key_file" ]; then
      key="$(tr -d '\r\n' < "$key_file")"
      if [ -n "$key" ]; then
        ${pkgs.systemd}/bin/systemctl --user set-environment "GEMINI_API_KEY=$key"
      fi
    fi
  '';

  adcSessionVars = lib.optionalAttrs (auth.mode == "adc") {
    AGY_ADC_AUTH = "true";
    GOOGLE_APPLICATION_CREDENTIALS = auth.agenixPaths.adc;
  };
in {
  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      home.packages = [
        pkgs.libsecret
        agyAuth
      ];
    }

    # Mode 1 (default): Personal Google OAuth via GNOME Keyring + optional agenix first-boot seed.
    (lib.mkIf (auth.mode == "oauth" && auth.seedKeyringFromAgenix) {
      systemd.user.services.antigravity-keyring-seed = {
        Unit = {
          Description = "Seed Antigravity OAuth token into GNOME Keyring from agenix if absent";
          After = ["graphical-session.target"];
          PartOf = ["graphical-session.target"];
          ConditionPathExists = auth.agenixPaths.oauthToken;
        };
        Service = {
          Type = "oneshot";
          ExecStart = "${agyAuth}/bin/agy-auth seed";
        };
        Install = {
          WantedBy = ["graphical-session.target"];
        };
      };
    })

    # Mode 2: Direct Gemini API Key (CLI & SDK only).
    # Official docs: `modelProvider = "gemini"` MUST be paired with `GEMINI_API_KEY`, otherwise
    # CLI startup fails; conversely, `GEMINI_API_KEY` alone has no effect without `modelProvider`.
    (lib.mkIf (auth.mode == "gemini-api-key") {
      programs.antigravity-cli.settings.modelProvider = "gemini";

      systemd.user.services.antigravity-gemini-api-key-env = {
        Unit = {
          Description = "Export agenix GEMINI_API_KEY into systemd user environment for Antigravity";
          After = ["graphical-session.target"];
          PartOf = ["graphical-session.target"];
          ConditionPathExists = auth.agenixPaths.geminiApiKey;
        };
        Service = {
          Type = "oneshot";
          ExecStart = "${geminiApiKeyEnvScript}";
        };
        Install = {
          WantedBy = ["graphical-session.target"];
        };
      };
    })

    # Mode 3: Google Cloud Application Default Credentials / Vertex AI (App + CLI).
    (lib.mkIf (auth.mode == "adc") {
      home.sessionVariables = adcSessionVars;
      systemd.user.sessionVariables = adcSessionVars;
      nixDots.antigravity.app.config.userSettings.enableAdc = lib.mkDefault true;
    })
  ]);
}
