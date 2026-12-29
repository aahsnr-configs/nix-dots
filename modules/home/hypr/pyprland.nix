# Pyprland plugin config (drop-down scratchpads and fallback window expose) and systemd user service.
# Plain-English summary:
# - `Super+P` -> `T` / `N` / `Y` toggles drop-down Kitty, Luciole, or Yazi overlays that auto-hide on unfocus.
# - `Super+Ctrl+B` triggers window expose (`binds.nix`); cursor zoom uses Hyprland 0.57's native `cursor:zoom_factor` (`binds.nix`).
# - Scratchpads launch via `exec runapp --scope --slice=app.slice --` so they detach from `pyprland.service`'s
#   cgroup (surviving restarts) while preserving the exact spawned PID for Pyprland's `process_tracking`.
{
  lib,
  pkgs,
  ...
}: let
  runappBin = lib.getExe pkgs.runapp;
  runappScope = cmd: "exec ${runappBin} --scope --slice=app.slice -- ${cmd}";
  config = {
    pyprland.plugins = [
      "expose"
      "scratchpads"
    ];

    expose.include_special = false;

    scratchpads = {
      term = {
        command = runappScope "kitty --class kitty-dropterm";
        class = "kitty-dropterm";
        size = "70% 70%";
        margin = 50;
        animation = "fromTop";
        unfocus = "hide";
        smart_focus = false;
      };
      tuifm = {
        command = runappScope "luciole";
        # Omit `class` and track by spawned PID (`process_tracking = true`, default) with `lazy = true`
        # so Pyprland does not inject a global `dev.noctalia.luciole` windowrule hijacking regular windows.
        lazy = true;
        size = "65% 65%";
        margin = 50;
        animation = "fromBottom";
        unfocus = "hide";
        smart_focus = false;
      };
      yazi = {
        command = runappScope "kitty --class pypr-yazi -e yazi";
        class = "pypr-yazi";
        size = "80% 80%";
        margin = 50;
        animation = "fromBottom";
        unfocus = "hide";
        smart_focus = false;
      };
    };
  };
  # Deterministic focus-preserving scratchpad toggle wrapper across all Hyprland layouts.
  # Focuses the saved pre-scratchpad window BEFORE invoking `pypr toggle` on hide so Hyprland's
  # `movetoworkspacesilent` (`window == focusState()->window()`) skips its off-screen OLDMIDDLE /
  # `POLDWS->getFirstWindow()` fallback (zero wrong-window flash and zero Papyrus tape whip-pan).
  # Uses session `hyprctl` from PATH so this wrapper never pulls Hyprland into its closure.
  pyprToggle = pkgs.writeShellApplication {
    name = "pypr-toggle";
    runtimeInputs = [
      pkgs.pyprland
      pkgs.jq
      pkgs.coreutils
    ];
    text = ''
      name="''${1:-}"
      if [[ -z "$name" ]]; then
        echo "Usage: pypr-toggle <scratchpad>" >&2
        exit 2
      fi

      his="''${HYPRLAND_INSTANCE_SIGNATURE:-}"
      rt="''${XDG_RUNTIME_DIR:-}"
      if [[ -z "$his" || -z "$rt" ]] || ! command -v hyprctl >/dev/null 2>&1; then
        exec pypr toggle "$name"
      fi

      state_dir="$rt/hypr/$his/pypr-focus"
      mkdir -p "$state_dir"
      prev_file="$state_dir/prev"
      tuifm_addr_file="$state_dir/addr-tuifm"

      active_win_json=$(hyprctl -j activewindow 2>/dev/null || printf '{}')
      active_ws_json=$(hyprctl -j activeworkspace 2>/dev/null || printf '{}')
      clients_json=$(hyprctl -j clients 2>/dev/null || printf '[]')

      active_addr=$(printf '%s' "$active_win_json" | jq -r '.address // ""')
      active_class=$(printf '%s' "$active_win_json" | jq -r '.class // ""')
      active_floating=$(printf '%s' "$active_win_json" | jq -r '.floating // false')
      active_win_ws_id=$(printf '%s' "$active_win_json" | jq -r '.workspace.id // ""')
      active_win_ws_name=$(printf '%s' "$active_win_json" | jq -r '.workspace.name // ""')
      active_ws_id=$(printf '%s' "$active_ws_json" | jq -r '.id // ""')

      tuifm_cached_addr=""
      if [[ -f "$tuifm_addr_file" ]]; then
        tuifm_cached_addr=$(<"$tuifm_addr_file")
      fi

      scratch_addr=""
      case "$name" in
        term)
          scratch_addr=$(printf '%s' "$clients_json" | jq -r --arg ws "$active_ws_id" '
            first(.[] | select(.mapped == true and .class == "kitty-dropterm" and (.workspace.id | tostring) == $ws) | .address) // ""
          ')
          ;;
        yazi)
          scratch_addr=$(printf '%s' "$clients_json" | jq -r --arg ws "$active_ws_id" '
            first(.[] | select(.mapped == true and .class == "pypr-yazi" and (.workspace.id | tostring) == $ws) | .address) // ""
          ')
          ;;
        tuifm)
          in_special=$(printf '%s' "$clients_json" | jq -r '
            any(.[]; .mapped == true and .workspace.name == "special:scratch_tuifm")
          ')
          if [[ "$in_special" != "true" ]]; then
            if [[ -n "$tuifm_cached_addr" ]]; then
              scratch_addr=$(printf '%s' "$clients_json" | jq -r --arg ws "$active_ws_id" --arg addr "$tuifm_cached_addr" '
                first(.[] | select(.mapped == true and .floating == true and .address == $addr and (.workspace.id | tostring) == $ws) | .address) // ""
              ')
            fi
            if [[ -z "$scratch_addr" && "$active_floating" == "true" && "$active_class" == "dev.noctalia.luciole" ]]; then
              scratch_addr="$active_addr"
            fi
          fi
          ;;
        *)
          scratch_addr=""
          ;;
      esac

      is_scratchpad_window() {
        local addr="$1" cls="$2" flt="$3"
        [[ "$cls" == "kitty-dropterm" || "$cls" == "pypr-yazi" ]] && return 0
        if [[ "$flt" == "true" && "$cls" == "dev.noctalia.luciole" ]]; then
          if [[ -n "$tuifm_cached_addr" && "$addr" == "$tuifm_cached_addr" ]]; then
            return 0
          fi
        fi
        return 1
      }

      if [[ -z "$scratch_addr" ]]; then
        if [[ -z "$active_addr" ]]; then
          rm -f "$prev_file"
        elif [[ "$active_addr" =~ ^0x[0-9a-fA-F]+$ && -n "$active_ws_id" && "$active_win_ws_id" == "$active_ws_id" && "$active_win_ws_name" != special:* ]]; then
          if ! is_scratchpad_window "$active_addr" "$active_class" "$active_floating"; then
            tmp_prev=$(mktemp "$state_dir/prev.XXXXXX")
            printf '%s %s\n' "$active_addr" "$active_ws_id" >"$tmp_prev"
            mv -f "$tmp_prev" "$prev_file"
          fi
        fi

        pypr toggle "$name" || true

        if [[ "$name" == "tuifm" ]]; then
          new_win_json=$(hyprctl -j activewindow 2>/dev/null || printf '{}')
          new_addr=$(printf '%s' "$new_win_json" | jq -r '.address // ""')
          new_cls=$(printf '%s' "$new_win_json" | jq -r '.class // ""')
          new_flt=$(printf '%s' "$new_win_json" | jq -r '.floating // false')
          if [[ "$new_addr" =~ ^0x[0-9a-fA-F]+$ && "$new_cls" == "dev.noctalia.luciole" && "$new_flt" == "true" ]]; then
            tmp_addr=$(mktemp "$state_dir/addr.XXXXXX")
            printf '%s\n' "$new_addr" >"$tmp_addr"
            mv -f "$tmp_addr" "$tuifm_addr_file"
          fi
        fi
        exit 0
      fi

      prev_addr=""
      prev_ws_id=""
      if [[ -f "$prev_file" ]]; then
        read -r prev_addr prev_ws_id <"$prev_file" || true
      fi

      should_restore="false"
      if [[ "$active_addr" == "$scratch_addr" && "$prev_addr" =~ ^0x[0-9a-fA-F]+$ && -n "$prev_ws_id" && "$prev_ws_id" == "$active_ws_id" && "$prev_addr" != "$scratch_addr" ]]; then
        prev_still_mapped=$(printf '%s' "$clients_json" | jq -r --arg addr "$prev_addr" --arg ws "$prev_ws_id" '
          any(.[]; .mapped == true and .address == $addr and (.workspace.id | tostring) == $ws)
        ')
        if [[ "$prev_still_mapped" == "true" ]]; then
          should_restore="true"
        fi
      fi

      if [[ "$should_restore" == "true" ]]; then
        hyprctl dispatch focuswindow "address:$prev_addr" >/dev/null 2>&1 || true
      fi

      pypr toggle "$name" || true

      if [[ "$should_restore" == "true" ]]; then
        post_ws_id=$(hyprctl -j activeworkspace 2>/dev/null | jq -r '.id // ""' || true)
        post_addr=$(hyprctl -j activewindow 2>/dev/null | jq -r '.address // ""' || true)
        if [[ "$post_ws_id" == "$prev_ws_id" && "$post_addr" != "$prev_addr" ]]; then
          post_clients=$(hyprctl -j clients 2>/dev/null || printf '[]')
          prev_alive=$(printf '%s' "$post_clients" | jq -r --arg addr "$prev_addr" --arg ws "$prev_ws_id" '
            any(.[]; .mapped == true and .address == $addr and (.workspace.id | tostring) == $ws)
          ')
          if [[ "$prev_alive" == "true" ]]; then
            hyprctl dispatch focuswindow "address:$prev_addr" >/dev/null 2>&1 || true
          fi
        fi
      fi
    '';
  };
  cleanupStaleSock = pkgs.writeShellApplication {
    name = "pypr-cleanup-stale-sock";
    runtimeInputs = [pkgs.coreutils];
    text = ''
      his="''${HYPRLAND_INSTANCE_SIGNATURE:-}"
      rt="''${XDG_RUNTIME_DIR:-}"
      if [[ -n "$his" && -n "$rt" ]]; then
        rm -f "$rt/hypr/$his/.pyprland.sock"
      fi
    '';
  };
in {
  home.packages = [pyprToggle];

  xdg.configFile."pypr/config.toml".source = (pkgs.formats.toml {}).generate "pypr-config.toml" config;

  systemd.user.services.pyprland = {
    Unit = {
      Description = "Pyprland Hyprland plugin daemon";
      PartOf = ["hyprland-session.target"];
      After = ["hyprland-session.target"];
      ConditionEnvironment = "HYPRLAND_INSTANCE_SIGNATURE";
    };
    Service = {
      ExecStartPre = lib.getExe cleanupStaleSock;
      ExecStart = lib.getExe' pkgs.pyprland "pypr";
      Restart = "on-failure";
      RestartSec = 2;
    };
    Install.WantedBy = ["hyprland-session.target"];
  };
}
