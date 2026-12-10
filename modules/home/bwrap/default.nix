# Raw Bubblewrap (bwrap) CLI sandboxing tools for untrusted repositories,
# document/archive parsers, and ad-hoc command execution.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.bwrap;

  pastaResolvConf = pkgs.writeText "bwrap-pasta-resolv.conf" ''
    nameserver 192.168.1.1
  '';

  pastaHosts = pkgs.writeText "bwrap-pasta-hosts" ''
    127.0.0.1 localhost
    ::1 localhost
    192.168.1.100 localhost
  '';

  bwrapRun = pkgs.writeShellApplication {
    name = "bwrap-run";
    runtimeInputs = [
      pkgs.bubblewrap
      pkgs.coreutils
      pkgs.passt
    ];
    text = ''
      set -euo pipefail

      usage() {
        cat <<'EOF'
      Usage: bwrap-run [OPTIONS] -- <COMMAND> [ARGS...]
             bwrap-run [OPTIONS] <COMMAND> [ARGS...]

      Run a CLI command inside a hardened Bubblewrap sandbox:
        - Isolated namespaces (--unshare-all --new-session --die-with-parent)
        - Empty ephemeral $HOME (/home/sandbox) and /tmp (no ~/.ssh, /run/agenix,
          ~/.config/gh, ~/.config/rclone, ~/.gemini, or D-Bus/SSH sockets)
        - Cleared environment (no secret env vars leaked)
        - Current working directory ($PWD) mounted read-only by default
        - Offline by default (--unshare-net)

      Options:
        --rw              Mount $PWD read-write instead of read-only
        --allow-home      Allow running from $HOME or / (otherwise refused to avoid mounting secrets)
        --net             Enable host networking (--share-net)
        --pasta           Enable outbound networking with isolated loopback (pasta)
        --aa-profile <P>  Stack an enforced AppArmor profile inside the sandbox (fail-closed)
        --ro <PATH>       Bind-mount an extra path read-only (repeatable)
        --rw-path <PATH>  Bind-mount an extra path read-write (repeatable)
        --env <VAR>       Pass through a specific host environment variable (repeatable)
        -h, --help        Show this help message
      EOF
      }

      rw_pwd=0
      allow_home=0
      net_mode="none"
      aa_profile=""
      declare -a extra_ro=()
      declare -a extra_rw=()
      declare -a pass_env=()

      while [ "$#" -gt 0 ]; do
        case "$1" in
          --rw)
            rw_pwd=1
            shift
            ;;
          --allow-home)
            allow_home=1
            shift
            ;;
          --net)
            net_mode="host"
            shift
            ;;
          --pasta)
            net_mode="pasta"
            shift
            ;;
          --aa-profile)
            if [ "$#" -lt 2 ]; then
              echo "bwrap-run: --aa-profile requires a profile name" >&2
              exit 2
            fi
            aa_profile="$2"
            shift 2
            ;;
          --ro)
            if [ "$#" -lt 2 ]; then
              echo "bwrap-run: --ro requires a path argument" >&2
              exit 2
            fi
            extra_ro+=("$2")
            shift 2
            ;;
          --rw-path)
            if [ "$#" -lt 2 ]; then
              echo "bwrap-run: --rw-path requires a path argument" >&2
              exit 2
            fi
            extra_rw+=("$2")
            shift 2
            ;;
          --env)
            if [ "$#" -lt 2 ]; then
              echo "bwrap-run: --env requires a variable name" >&2
              exit 2
            fi
            pass_env+=("$2")
            shift 2
            ;;
          -h|--help)
            usage
            exit 0
            ;;
          --)
            shift
            break
            ;;
          -*)
            echo "bwrap-run: unknown option: $1" >&2
            usage >&2
            exit 2
            ;;
          *)
            break
            ;;
        esac
      done

      if [ "$#" -eq 0 ]; then
        usage >&2
        exit 2
      fi

      workdir="$(pwd -P)"
      home_real="$(realpath -m "''${HOME:-/nonexistent}")"
      # Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
      is_never_bind_path() {
        case "$1" in
          /|/etc|/etc/*|/persist|/persist/*|/run/agenix|/run/agenix/*|/root|/root/*) return 0 ;;
          *) return 1 ;;
        esac
      }
      is_sensitive_workdir() {
        is_never_bind_path "$1" && return 0
        case "$1" in
          /home|/var|"$home_real"|"$home_real/.ssh"|"$home_real/.ssh/"*|"$home_real/.gnupg"|"$home_real/.gnupg/"*) return 0 ;;
          *) return 1 ;;
        esac
      }
      if is_never_bind_path "$workdir"; then
        echo "bwrap-run: refusing to bind-mount sensitive system path '$workdir'." >&2
        exit 2
      fi
      if [ "$allow_home" -eq 0 ] && is_sensitive_workdir "$workdir"; then
        echo "bwrap-run: refusing to bind-mount '$workdir' (cd into a project directory, or pass --allow-home)." >&2
        exit 2
      fi

      declare -a bwrap_args=(
        --unshare-all
        --new-session
        --die-with-parent
        --clearenv
        --proc /proc
        --dev /dev
        --tmpfs /tmp
        --tmpfs /var/tmp
        --tmpfs /home/sandbox
        --ro-bind /nix/store /nix/store
        --ro-bind-try /run/current-system/sw /run/current-system/sw
        --ro-bind-try /etc/profiles/per-user /etc/profiles/per-user
        --ro-bind-try /etc/passwd /etc/passwd
        --ro-bind-try /etc/group /etc/group
        --ro-bind-try /etc/nsswitch.conf /etc/nsswitch.conf
        --ro-bind-try /etc/localtime /etc/localtime
        --ro-bind-try /etc/zoneinfo /etc/zoneinfo
        --ro-bind-try /etc/ssl /etc/ssl
        --ro-bind-try /etc/static/ssl /etc/static/ssl
        --ro-bind-try /etc/static/zoneinfo /etc/static/zoneinfo
        --ro-bind-try /etc/fonts /etc/fonts
        --ro-bind-try /etc/static/fonts /etc/static/fonts
        --setenv HOME /home/sandbox
        --setenv TMPDIR /tmp
        --setenv TERM "''${TERM:-xterm-256color}"
        --setenv LANG "''${LANG:-C.UTF-8}"
        --setenv PATH "''${PATH:-/run/current-system/sw/bin}"
        --setenv SSL_CERT_FILE "/etc/ssl/certs/ca-bundle.crt"
      )

      if [ "$net_mode" = "host" ]; then
        bwrap_args+=(
          --share-net
          --ro-bind-try /etc/resolv.conf /etc/resolv.conf
          --ro-bind-try /etc/hosts /etc/hosts
        )
      elif [ "$net_mode" = "pasta" ]; then
        bwrap_args+=(
          --share-net
          --ro-bind "${pastaResolvConf}" /etc/resolv.conf
          --ro-bind "${pastaHosts}" /etc/hosts
        )
      fi

      if [ "$rw_pwd" -eq 1 ]; then
        bwrap_args+=(--bind "$workdir" "$workdir")
      else
        bwrap_args+=(--ro-bind "$workdir" "$workdir")
      fi

      for path in "''${extra_ro[@]}"; do
        resolved="$(realpath -m "$path")"
        bwrap_args+=(--ro-bind "$resolved" "$resolved")
      done

      for path in "''${extra_rw[@]}"; do
        resolved="$(realpath -m "$path")"
        bwrap_args+=(--bind "$resolved" "$resolved")
      done

      for var in "''${pass_env[@]}"; do
        if [ -n "''${!var+x}" ]; then
          bwrap_args+=(--setenv "$var" "''${!var}")
        fi
      done

      if [ -n "$aa_profile" ]; then
        if [[ "$aa_profile" == *unconfined* ]] || [[ ! "$aa_profile" =~ ^[A-Za-z0-9][A-Za-z0-9._-]*$ ]]; then
          echo "bwrap-run: --aa-profile rejects invalid or unconfined profile name: '$aa_profile'." >&2
          exit 2
        fi

        case "$aa_profile" in
          nixdots-*)
            ;;
          *)
            aa_profile="nixdots-$aa_profile"
            ;;
        esac

        if [ ! -r /sys/module/apparmor/parameters/enabled ] || [ "$(cat /sys/module/apparmor/parameters/enabled)" != "Y" ]; then
          echo "bwrap-run: --aa-profile requested ($aa_profile), but AppArmor is not active in the kernel (failing closed)." >&2
          exit 1
        fi

        if [ -r /proc/self/attr/current ]; then
          current_label="$(tr -d '\0\n' < /proc/self/attr/current)"
          if [ "$current_label" != "unconfined" ]; then
            echo "bwrap-run: --aa-profile ($aa_profile) cannot transition from an already-confined process ($current_label) under PR_SET_NO_NEW_PRIVS (failing closed)." >&2
            exit 1
          fi
        fi

        bwrap_args+=(--chdir "$workdir" -- "${pkgs.apparmor-bin-utils}/bin/aa-exec" -p "$aa_profile" -- "$@")
      else
        bwrap_args+=(--chdir "$workdir" -- "$@")
      fi

      if [ "$net_mode" = "pasta" ]; then
        exec pasta \
          --config-net \
          --no-dhcp \
          --no-dhcpv6 \
          --no-ra \
          --no-map-gw \
          --tcp-ns none \
          --udp-ns none \
          --tcp-ports none \
          --udp-ports none \
          --ns-ifname eth0 \
          --address 192.168.1.100 \
          --netmask 255.255.255.0 \
          --gateway 192.168.1.1 \
          --mac-addr 52:54:00:12:34:56 \
          --dns-forward 192.168.1.1 \
          --search none \
          -- bwrap "''${bwrap_args[@]}"
      else
        exec bwrap "''${bwrap_args[@]}"
      fi
    '';
  };

  bwrapShell = pkgs.writeShellApplication {
    name = "bwrap-shell";
    runtimeInputs = [
      bwrapRun
      pkgs.bashInteractive
    ];
    text = ''
      set -euo pipefail
      export PS1='[sandbox \W]\$ '
      exec bwrap-run --rw --env PS1 "$@" -- "${pkgs.bashInteractive}/bin/bash" --norc --noprofile
    '';
  };

  bwrapInspect = pkgs.writeShellApplication {
    name = "bwrap-inspect";
    runtimeInputs = [bwrapRun];
    text = ''
      set -euo pipefail
      if [ "$#" -eq 0 ]; then
        echo "Usage: bwrap-inspect <COMMAND> [ARGS...]" >&2
        echo "Runs a parser/inspector offline with \$PWD mounted read-only." >&2
        exit 2
      fi
      exec bwrap-run -- "$@"
    '';
  };

  sandboxedRepomix = pkgs.writeShellApplication {
    name = "repomix";
    runtimeInputs = [
      bwrapRun
      pkgs.coreutils
    ];
    text = ''
      set -euo pipefail

      is_remote=0
      for arg in "$@"; do
        case "$arg" in
          --remote|--remote=*)
            is_remote=1
            break
            ;;
        esac
      done

      if [ "$is_remote" -eq 1 ]; then
        # Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
        # Isolate networked --remote runs inside an empty temp dir so local files in
        # $PWD or $HOME are never exposed rw to the sandbox, then copy regular output back.
        orig_pwd="$(pwd -P)"
        stage_dir="$(mktemp -d)"
        trap 'rm -rf "$stage_dir"' EXIT
        (
          cd "$stage_dir"
          bwrap-run --rw --pasta -- "${lib.getExe pkgs.repomix}" "$@"
        )
        for out_file in "$stage_dir"/*; do
          [ -f "$out_file" ] && [ ! -L "$out_file" ] || continue
          cp -f -- "$out_file" "$orig_pwd/$(basename "$out_file")"
        done
      else
        exec bwrap-run --rw -- "${lib.getExe pkgs.repomix}" "$@"
      fi
    '';
  };
in {
  options.nixDots.bwrap = {
    enable = lib.mkEnableOption "raw Bubblewrap CLI sandboxing utilities" // {default = true;};
  };

  config = {
    home.packages =
      if cfg.enable
      then [
        bwrapRun
        bwrapShell
        bwrapInspect
        sandboxedRepomix
      ]
      else [
        pkgs.repomix
      ];
  };
}
