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
      pkgs.libsecret
    ];
    text = ''
            AUTH_MODE=${lib.escapeShellArg auth.mode}
            OAUTH_AGE_PATH=${lib.escapeShellArg auth.agenixPaths.oauthToken}
            GEMINI_KEY_PATH=${lib.escapeShellArg auth.agenixPaths.geminiApiKey}
            ADC_AGE_PATH=${lib.escapeShellArg auth.agenixPaths.adc}
            PLUGIN_SECRETS_AGE_PATH=${lib.escapeShellArg auth.agenixPaths.pluginSecrets}
            PLUGIN_SECRETS_LINK="$HOME/.config/antigravity/plugin-secrets.json"
            KEYRING_SERVICE="gemini"
            KEYRING_USER="antigravity"
            # libsecret's `secret-tool store --collection` requires a full D-Bus object path (or 'default').
            KEYRING_COLLECTION_PATH="/org/freedesktop/secrets/collection/login"
            KEYRING_LABEL="Password for 'antigravity' on 'gemini'"
            EXPORT_TMPDIR=""

            cleanup_export_tmpdir() {
              if [ -n "$EXPORT_TMPDIR" ] && [ -d "$EXPORT_TMPDIR" ]; then
                rm -rf -- "$EXPORT_TMPDIR"
              fi
              EXPORT_TMPDIR=""
            }

            secret_service_ready() {
              local reply
              reply="$(dbus-send --session --dest=org.freedesktop.DBus --type=method_call --print-reply \
                /org/freedesktop/DBus org.freedesktop.DBus.NameHasOwner string:org.freedesktop.secrets \
                2>/dev/null || true)"
              grep -q "boolean true" <<< "$reply"
            }

            login_collection_state() {
              local reply
              reply="$(dbus-send --session --dest=org.freedesktop.secrets --type=method_call --print-reply \
                "$KEYRING_COLLECTION_PATH" org.freedesktop.DBus.Properties.Get \
                string:org.freedesktop.Secret.Collection string:Locked 2>/dev/null || true)"
              if grep -q "boolean false" <<< "$reply"; then
                echo "unlocked"
              elif grep -q "boolean true" <<< "$reply"; then
                echo "locked"
              else
                echo "unknown"
              fi
            }

            keyring_item_paths() {
              local reply line
              # Query D-Bus SearchItems directly: `secret-tool search` truncates object paths via
              # `strrchr(path, '/')` to `[/<id>]` (dropping collection names) and prints secrets.
              reply="$(dbus-send --session --dest=org.freedesktop.secrets --type=method_call --print-reply \
                /org/freedesktop/secrets org.freedesktop.Secret.Service.SearchItems \
                "dict:string:string:service,$KEYRING_SERVICE,username,$KEYRING_USER" \
                2>/dev/null || true)"
              while IFS= read -r line; do
                if [[ "$line" =~ object\ path\ \"(/org/freedesktop/secrets/[^\"]+)\" ]]; then
                  printf '%s\n' "''${BASH_REMATCH[1]}"
                fi
              done <<< "$reply"
            }

            has_login_keyring_token() {
              local paths
              paths="$(keyring_item_paths)"
              grep -q "^$KEYRING_COLLECTION_PATH/" <<< "$paths"
            }

            has_other_keyring_token() {
              local paths
              paths="$(keyring_item_paths)"
              grep -q '^/org/freedesktop/secrets/' <<< "$paths" \
                && grep -qv "^$KEYRING_COLLECTION_PATH/" <<< "$paths"
            }

            cmd_status() {
              if [ $# -gt 0 ]; then
                echo "agy-auth status: unexpected argument: $1" >&2
                return 2
              fi
              echo "Antigravity auth status (no secrets printed)"
              echo "  configured mode:      $AUTH_MODE"
              echo "  auto-update disabled: ''${AGY_CLI_DISABLE_AUTO_UPDATE:-unset}"
              echo "  auto-compact target:  ''${AGY_CLI_AUTO_COMPACT_OVERRIDE:-unset}"

              if command -v agy >/dev/null 2>&1; then
                echo "  agy binary:           $(command -v agy) ($(agy --version 2>/dev/null || echo 'unknown'))"
              else
                echo "  agy binary:           MISSING"
              fi

              if secret_service_ready; then
                local lock_state
                lock_state="$(login_collection_state)"
                echo "  secret-service dbus:  active (org.freedesktop.secrets, login=$lock_state)"
                if [ "$lock_state" = "locked" ]; then
                  echo "  keyring oauth token:  LOCKED (unlock GNOME Keyring 'login' collection first)"
                elif has_login_keyring_token; then
                  if has_other_keyring_token; then
                    echo "  keyring oauth token:  present in 'login' (WARNING: duplicate item exists in another collection)"
                  else
                    echo "  keyring oauth token:  present ($KEYRING_COLLECTION_PATH, service=$KEYRING_SERVICE, username=$KEYRING_USER)"
                  fi
                elif has_other_keyring_token; then
                  echo "  keyring oauth token:  WRONG COLLECTION (found outside 'login'; run 'agy-auth seed' or 'agy-auth login')"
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

              if [ -L "$PLUGIN_SECRETS_LINK" ]; then
                if [ -r "$PLUGIN_SECRETS_LINK" ]; then
                  echo "  plugin secrets link:  readable ($PLUGIN_SECRETS_LINK -> $(readlink -- "$PLUGIN_SECRETS_LINK"))"
                else
                  echo "  plugin secrets link:  BROKEN/UNREADABLE ($PLUGIN_SECRETS_LINK)"
                fi
              elif [ -r "$PLUGIN_SECRETS_LINK" ]; then
                echo "  plugin secrets link:  readable file ($PLUGIN_SECRETS_LINK)"
              else
                echo "  plugin secrets link:  not present ($PLUGIN_SECRETS_LINK)"
              fi
            }

            cmd_seed() {
              local force=0 wait=0
              while [ $# -gt 0 ]; do
                case "$1" in
                  --force) force=1 ;;
                  --wait) wait=1 ;;
                  *)
                    echo "agy-auth seed: unknown argument: $1 (expected [--force] [--wait])" >&2
                    return 2
                    ;;
                esac
                shift
              done

              if [ ! -r "$OAUTH_AGE_PATH" ]; then
                echo "agy-auth: no readable agenix seed at $OAUTH_AGE_PATH; skipping." >&2
                return 0
              fi

              if [ "$wait" -eq 1 ]; then
                local attempt=0
                while [ "$attempt" -lt 20 ]; do
                  if secret_service_ready && [ "$(login_collection_state)" = "unlocked" ]; then
                    break
                  fi
                  attempt=$((attempt + 1))
                  sleep 0.5
                done
              fi

              if ! secret_service_ready; then
                echo "agy-auth: org.freedesktop.secrets D-Bus service is unavailable; cannot seed keyring." >&2
                return 1
              fi

              local lock_state
              lock_state="$(login_collection_state)"
              if [ "$lock_state" = "locked" ]; then
                echo "agy-auth: GNOME Keyring 'login' collection ($KEYRING_COLLECTION_PATH) is locked; unlock it before seeding." >&2
                return 1
              fi

              if [ "$force" -eq 0 ] && has_login_keyring_token; then
                echo "agy-auth: keyring 'login' collection already contains an Antigravity OAuth token (use --force to overwrite)."
                return 0
              fi

              local payload
              payload="$(cat -- "$OAUTH_AGE_PATH")"
              while [[ "$payload" == *$'\r' ]]; do
                payload="''${payload%$'\r'}"
              done
              if [ -z "$(tr -d '[:space:]' <<< "$payload")" ]; then
                echo "agy-auth: $OAUTH_AGE_PATH is empty; refusing to seed." >&2
                return 1
              fi

              # Linux zalando/go-keyring (keyring_unix.go) stores and reads secrets verbatim in the
              # `login` collection with no base64 decoding; `go-keyring-base64:` is macOS-only.
              if [[ "$payload" == go-keyring-base64:* ]]; then
                echo "agy-auth: $OAUTH_AGE_PATH uses macOS-only 'go-keyring-base64:' encoding; decode it to raw UTF-8 JSON for Linux Secret Service before seeding." >&2
                return 1
              fi

              printf '%s' "$payload" | secret-tool store \
                --collection="$KEYRING_COLLECTION_PATH" \
                --label="$KEYRING_LABEL" \
                service "$KEYRING_SERVICE" \
                username "$KEYRING_USER"
              echo "agy-auth: seeded GNOME Keyring ($KEYRING_COLLECTION_PATH, $KEYRING_SERVICE/$KEYRING_USER) from $OAUTH_AGE_PATH."
            }

            cmd_export_age() {
              if [ $# -gt 1 ]; then
                echo "agy-auth export-age: expected at most 1 argument ([file.age])." >&2
                return 2
              fi
              local target="''${1:-secrets/antigravity-oauth-token.age}"
              if ! command -v agenix >/dev/null 2>&1; then
                echo "agy-auth: 'agenix' is not in PATH." >&2
                return 1
              fi
              if [ ! -f "secrets.nix" ]; then
                echo "agy-auth: run this from your nix-dots repo root (where secrets.nix lives)." >&2
                return 1
              fi
              if ! secret_service_ready; then
                echo "agy-auth: org.freedesktop.secrets D-Bus service is unavailable." >&2
                return 1
              fi
              if [ "$(login_collection_state)" = "locked" ]; then
                echo "agy-auth: GNOME Keyring 'login' collection ($KEYRING_COLLECTION_PATH) is locked; unlock it first." >&2
                return 1
              fi
              if ! has_login_keyring_token; then
                if has_other_keyring_token; then
                  echo "agy-auth: OAuth token found only outside 'login' ($KEYRING_COLLECTION_PATH); sign in via 'agy-auth login' so go-keyring stores it in 'login'." >&2
                else
                  echo "agy-auth: no token found in GNOME Keyring 'login' collection ($KEYRING_SERVICE/$KEYRING_USER). Sign in first with 'agy-auth login'." >&2
                fi
                return 1
              fi
              if has_other_keyring_token; then
                echo "agy-auth: duplicate ($KEYRING_SERVICE/$KEYRING_USER) item exists outside 'login'; remove the duplicate before exporting so 'secret-tool lookup' cannot pick the wrong collection." >&2
                return 1
              fi
              if [ ! -d /dev/shm ] || [ ! -w /dev/shm ]; then
                echo "agy-auth: /dev/shm is not a writable tmpfs; refusing to write OAuth token to disk." >&2
                return 1
              fi

              # Use RAM-backed tmpfs (/dev/shm) with 0700/0600 permissions so the token never touches disk.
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
      cat -- "$AGY_EXPORT_TOKEN_FILE" > "$1"
      EDITOR_EOF
              chmod 0700 "$writer_script"
              local -a agenix_args=(-e "$target")
              local pq_admin_key="''${XDG_CONFIG_HOME:-$HOME/.config}/age/admin-pq.key"
              if [ -r "$pq_admin_key" ]; then
                agenix_args=(-i "$pq_admin_key" -e "$target")
              elif [ -r "$HOME/.ssh/id_ed25519_agenix_admin" ]; then
                agenix_args=(-i "$HOME/.ssh/id_ed25519_agenix_admin" -e "$target")
              fi
              AGY_EXPORT_TOKEN_FILE="$token_file" EDITOR="$writer_script" agenix "''${agenix_args[@]}"
              echo "agy-auth: encrypted keyring OAuth token into $target."
            }

            cmd_login() {
              if [ $# -gt 0 ]; then
                echo "agy-auth login: unexpected argument: $1" >&2
                return 2
              fi
              if ! command -v agy >/dev/null 2>&1; then
                echo "agy-auth: 'agy' is not in PATH." >&2
                return 1
              fi
              if secret_service_ready && [ "$(login_collection_state)" != "locked" ] && has_login_keyring_token; then
                echo "agy-auth: a keyring OAuth token already exists in 'login'; run '/logout' inside agy first to switch accounts." >&2
              fi
              exec agy
            }

            case "''${1:-status}" in
              status) shift || true; cmd_status "$@" ;;
              seed) shift; cmd_seed "$@" ;;
              export-age) shift; cmd_export_age "$@" ;;
              login) shift; cmd_login "$@" ;;
              -h|--help|help)
                cat <<HELP
      Usage: agy-auth <command>

      Commands:
        status                 Inspect Antigravity auth/keyring/agenix health (never prints secrets)
        seed [--force] [--wait]
                               Seed GNOME Keyring ('login' collection) from $OAUTH_AGE_PATH if absent
        export-age [file.age]  Encrypt live keyring OAuth token into secrets/antigravity-oauth-token.age
        login                  Launch interactive 'agy' (auto-starts OAuth when logged out; use '/logout' to switch)
      HELP
                ;;
              *)
                echo "Unknown subcommand: $1 (try 'agy-auth --help')" >&2
                exit 2
                ;;
            esac
    '';
  };

  geminiApiKeyEnvScript = pkgs.writeShellApplication {
    name = "antigravity-load-gemini-api-key";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.systemd
    ];
    text = ''
      key_file=${lib.escapeShellArg auth.agenixPaths.geminiApiKey}
      if [ -r "$key_file" ]; then
        key="$(tr -d '\r\n' < "$key_file")"
        if [ -n "$key" ]; then
          export GEMINI_API_KEY="$key"
          systemctl --user import-environment GEMINI_API_KEY
        fi
      fi
    '';
  };

  settingsJsonPath = "${config.home.homeDirectory}/.gemini/antigravity-cli/settings.json";
  sharedConfigJsonPath = "${config.home.homeDirectory}/.gemini/config/config.json";
  hasSharedConfig = cfg.plugins.enable || (cfg.app.config != {});

  mkDeleteJsonKey = {
    path,
    checkExpr,
    deleteExpr,
    label,
  }: ''
    if [[ -v DRY_RUN ]]; then
      verboseEcho ${lib.escapeShellArg "Would remove stale ${label} from ${path} if present"}
    else
      (
        target_path=${lib.escapeShellArg path}
        tmp_file=""
        trap '[[ -z "$tmp_file" ]] || rm -f -- "$tmp_file"' EXIT
        if [[ -f "$target_path" && ! -L "$target_path" ]]; then
          if ${lib.getExe pkgs.jaq} -e ${lib.escapeShellArg checkExpr} "$target_path" >/dev/null 2>&1; then
            verboseEcho ${lib.escapeShellArg "Removing stale ${label} from ${path}"}
            tmp_file="$(${lib.getExe' pkgs.coreutils "mktemp"} "$target_path.XXXXXX")"
            ${lib.getExe pkgs.jaq} ${lib.escapeShellArg deleteExpr} "$target_path" > "$tmp_file"
            ${lib.getExe' pkgs.coreutils "chmod"} 600 "$tmp_file"
            ${lib.getExe' pkgs.coreutils "mv"} -f -- "$tmp_file" "$target_path"
            tmp_file=""
          fi
        fi
      )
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
          After = [
            "graphical-session.target"
            "gnome-keyring-daemon.service"
          ];
          PartOf = ["graphical-session.target"];
          ConditionPathExists = auth.agenixPaths.oauthToken;
        };
        Service = {
          Type = "oneshot";
          ExecStart = "${agyAuth}/bin/agy-auth seed --wait";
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
      programs.antigravity-cli.settings.modelProvider = lib.mkIf cfg.cli.enable (lib.mkDefault "gemini");

      # Export for POSIX login shells (bash, zsh, TTY, SSH) in addition to systemd user sessions.
      home.sessionVariablesExtra = ''
        if [ -r ${lib.escapeShellArg auth.agenixPaths.geminiApiKey} ]; then
          GEMINI_API_KEY="$(${lib.getExe' pkgs.coreutils "tr"} -d '\r\n' < ${lib.escapeShellArg auth.agenixPaths.geminiApiKey})"
          if [ -n "$GEMINI_API_KEY" ]; then
            export GEMINI_API_KEY
          else
            unset GEMINI_API_KEY
          fi
        fi
      '';

      systemd.user.services.antigravity-gemini-api-key-env = {
        Unit = {
          Description = "Export agenix GEMINI_API_KEY into systemd user environment for Antigravity";
          Before = ["graphical-session-pre.target"];
          ConditionPathExists = auth.agenixPaths.geminiApiKey;
        };
        Service = {
          Type = "oneshot";
          ExecStart = "${geminiApiKeyEnvScript}/bin/antigravity-load-gemini-api-key";
        };
        Install = {
          WantedBy = ["default.target"];
        };
      };
    })

    # Clear stale systemd user GEMINI_API_KEY (without clobbering an unrelated key) and mutable
    # `"modelProvider": "gemini"` when switching away from `gemini-api-key` mode.
    (lib.mkIf (auth.mode != "gemini-api-key") {
      home.activation.antigravityClearGeminiApiKeyState =
        lib.hm.dag.entryAfter (
          if cfg.cli.enable && cfg.mutableSettings
          then ["antigravitySettings"]
          else ["writeBoundary"]
        ) ''
          if [[ ! -v DRY_RUN ]]; then
            (
              cur_env="$(${pkgs.systemd}/bin/systemctl --user show-environment 2>/dev/null || true)"
              cur_line="$(${lib.getExe pkgs.gnugrep} -m1 '^GEMINI_API_KEY=' <<< "$cur_env" || true)"
              if [[ -n "$cur_line" ]]; then
                key_file=${lib.escapeShellArg auth.agenixPaths.geminiApiKey}
                should_unset=1
                if [[ -r "$key_file" ]]; then
                  expected_key="$(${lib.getExe' pkgs.coreutils "tr"} -d '\r\n' < "$key_file")"
                  if [[ -n "$expected_key" && "''${cur_line#GEMINI_API_KEY=}" != "$expected_key" ]]; then
                    should_unset=0
                  fi
                fi
                if [[ "$should_unset" -eq 1 ]]; then
                  verboseEcho "Unsetting stale GEMINI_API_KEY from systemd user environment"
                  ${pkgs.systemd}/bin/systemctl --user unset-environment GEMINI_API_KEY >/dev/null 2>&1 || true
                fi
              fi
            )
          fi
          ${lib.optionalString (cfg.cli.enable && cfg.mutableSettings && !(cfg.cli.settings ? modelProvider)) (
            mkDeleteJsonKey {
              path = settingsJsonPath;
              checkExpr = ''.modelProvider == "gemini"'';
              deleteExpr = "del(.modelProvider)";
              label = ''modelProvider="gemini"'';
            }
          )}
        '';
    })

    # Mode 3: Google Cloud Application Default Credentials / Vertex AI (App + CLI).
    (lib.mkIf (auth.mode == "adc") {
      home.sessionVariables = adcSessionVars;
      systemd.user.sessionVariables = adcSessionVars;
      nixDots.antigravity.app.config.userSettings.enableAdc = lib.mkDefault true;
    })

    # Clear stale ADC systemd env and mutable `userSettings.enableAdc = true` when switching away
    # from `adc` mode (unless explicitly pinned in `app.config.userSettings.enableAdc`).
    (lib.mkIf (auth.mode != "adc") {
      home.activation.antigravityClearAdcState =
        lib.hm.dag.entryAfter (
          if hasSharedConfig && cfg.mutableSettings
          then ["antigravitySharedConfig"]
          else ["writeBoundary"]
        ) ''
          if [[ ! -v DRY_RUN ]]; then
            (
              cur_env="$(${pkgs.systemd}/bin/systemctl --user show-environment 2>/dev/null || true)"
              if ${lib.getExe pkgs.gnugrep} -q '^AGY_ADC_AUTH=' <<< "$cur_env"; then
                verboseEcho "Unsetting stale AGY_ADC_AUTH from systemd user environment"
                ${pkgs.systemd}/bin/systemctl --user unset-environment AGY_ADC_AUTH >/dev/null 2>&1 || true
              fi
              cur_adc="$(${lib.getExe pkgs.gnugrep} -m1 '^GOOGLE_APPLICATION_CREDENTIALS=' <<< "$cur_env" || true)"
              if [[ "$cur_adc" == "GOOGLE_APPLICATION_CREDENTIALS="${lib.escapeShellArg auth.agenixPaths.adc} ]]; then
                verboseEcho "Unsetting stale GOOGLE_APPLICATION_CREDENTIALS from systemd user environment"
                ${pkgs.systemd}/bin/systemctl --user unset-environment GOOGLE_APPLICATION_CREDENTIALS >/dev/null 2>&1 || true
              fi
            )
          fi
          ${lib.optionalString (cfg.mutableSettings && !((cfg.app.config.userSettings or {}) ? enableAdc)) (
            mkDeleteJsonKey {
              path = sharedConfigJsonPath;
              checkExpr = ".userSettings?.enableAdc == true";
              deleteExpr = "del(.userSettings.enableAdc)";
              label = "userSettings.enableAdc=true";
            }
          )}
        '';
    })
  ]);
}
