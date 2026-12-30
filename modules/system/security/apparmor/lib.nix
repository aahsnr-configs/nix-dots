# Shared pure-Nix helpers, sensitive boundaries, and schema types for
# selective enforce-only AppArmor confinement in nix-dots.
{lib}: let
  inherit (lib) mkEnableOption mkOption types;

  # 15 sensitive boundary groups tailored to nix-dots's secrets, credentials,
  # user PATH/persistence surfaces, and local privilege-escalation vectors.
  sensitiveGroups = {
    agenix = {
      homeRoots = [];
      denyRules = ''
        deny /run/agenix{,.d}/{,**} rwklmx,
        deny /persist/etc/ssh/{,**} rwklmx,
      '';
      allowRules = ''
        /run/agenix{,.d}/{,**} r,
      '';
    };

    ssh-identities = {
      homeRoots = [".ssh"];
      denyRules = ''
        deny @{HOME}/.ssh/id_* rwklmx,
        deny @{HOME}/.ssh/*.{key,p12,pem,pfx} rwklmx,
      '';
      allowRules = ''
        owner @{HOME}/.ssh/id_* r,
        owner @{HOME}/.ssh/*.{key,p12,pem,pfx} r,
      '';
    };

    ssh-config = {
      homeRoots = [".ssh"];
      denyRules = ''
        deny @{HOME}/.ssh/{config,known_hosts}{,.old} rwklmx,
      '';
      allowRules = ''
        owner @{HOME}/.ssh/ r,
        owner @{HOME}/.ssh/{config,known_hosts}{,.old} r,
      '';
    };

    ssh-agent = {
      homeRoots = [];
      denyRules = ''
        deny @{run}/user/[0-9]*/ssh-agent rwklmx,
      '';
      allowRules = ''
        owner @{run}/user/[0-9]*/ssh-agent rw,
      '';
    };

    keyring = {
      homeRoots = [".local/share/keyrings"];
      denyRules = ''
        deny @{run}/user/[0-9]*/keyring/{,**} rwklmx,
        deny @{HOME}/.local/share/keyrings/{,**} rwklmx,
        deny dbus (send, receive) bus=session peer=(name=org.freedesktop.secrets),
      '';
      allowRules = ''
        owner @{run}/user/[0-9]*/keyring/{,**} rw,
        dbus (send, receive) bus=session peer=(name=org.freedesktop.secrets),
      '';
    };

    rclone-auth = {
      homeRoots = [".config/rclone"];
      denyRules = ''
        deny @{HOME}/.config/rclone/{,**} rwklmx,
      '';
      allowRules = ''
        owner @{HOME}/.config/rclone/{,**} rwk,
      '';
    };

    forge-auth = {
      homeRoots = [".config/gh"];
      denyRules = ''
        deny @{HOME}/.config/gh/{,**} rwklmx,
      '';
      allowRules = ''
        owner @{HOME}/.config/gh/{,**} rwk,
      '';
    };

    atuin-key = {
      homeRoots = [".local/share/atuin"];
      denyRules = ''
        deny @{HOME}/.local/share/atuin/key rwklmx,
      '';
      allowRules = ''
        owner @{HOME}/.local/share/atuin/key r,
      '';
    };

    gnupg = {
      homeRoots = [".gnupg"];
      denyRules = ''
        deny @{HOME}/.gnupg/{,**} rwklmx,
        deny @{run}/user/[0-9]*/gnupg/{,**} rwklmx,
      '';
      allowRules = ''
        owner @{HOME}/.gnupg/{,**} rwk,
        owner @{run}/user/[0-9]*/gnupg/{,**} rw,
      '';
    };

    bitwarden = {
      homeRoots = [".config/Bitwarden"];
      denyRules = ''
        deny @{HOME}/.config/Bitwarden/{,**} rwklmx,
      '';
      allowRules = ''
        owner @{HOME}/.config/Bitwarden/{,**} rwk,
      '';
    };

    llm-credentials = {
      homeRoots = [
        ".gemini"
        ".codex"
        ".claude"
        ".config/kilo"
        ".kilo"
        ".local/share/kilo"
      ];
      denyRules = ''
        deny @{HOME}/.gemini/{,**} rwklmx,
        deny @{HOME}/.codex/{,**} rwklmx,
        deny @{HOME}/.claude/{,**} rwklmx,
        deny @{HOME}/.config/kilo/{,**} rwklmx,
        deny @{HOME}/.kilo/{,**} rwklmx,
        deny @{HOME}/.local/share/kilo/{,**} rwklmx,
      '';
      allowRules = ''
        owner @{HOME}/.gemini/{,**} rwk,
        owner @{HOME}/.codex/{,**} rwk,
        owner @{HOME}/.claude/{,**} rwk,
        owner @{HOME}/.config/kilo/{,**} rwk,
        owner @{HOME}/.kilo/{,**} rwk,
        owner @{HOME}/.local/share/kilo/{,**} rwk,
      '';
    };

    # Protect nix-dots itself against tampering (read remains allowed unless otherwise blocked).
    nix-dots-repo = {
      homeRoots = ["Git/configs/nix-dots"];
      denyRules = ''
        deny @{HOME}/Git/configs/nix-dots/{,**} wklmx,
      '';
      allowRules = ''
        owner @{HOME}/Git/configs/nix-dots/{,**} rwk,
      '';
    };

    # Project-local .env secrets inside ~/Git (denied across application profiles by default).
    repo-dotenv = {
      homeRoots = [];
      denyRules = ''
        deny @{HOME}/Git/**/.env rwklmx,
        deny @{HOME}/Git/**/.env.* rwklmx,
      '';
      allowRules = ''
        owner @{HOME}/Git/**/.env r,
        owner @{HOME}/Git/**/.env.* r,
      '';
    };

    # Block silent persistence into $PATH bins (including non-dot ~/bin & ~/go/bin),
    # shell/WM startup configs, git hooks, and direnv files.
    user-persistence = {
      homeRoots = [
        "bin"
        "go/bin"
        ".local/bin"
        ".bin"
        ".cargo/bin"
        ".bun/bin"
        ".cache/.bun/bin"
        ".npm-global/bin"
        ".local/share/pnpm/bin"
        ".config/emacs/bin"
        ".config/fish"
        ".config/systemd/user"
        ".config/autostart"
        ".config/hypr"
        ".config/direnv"
        ".local/share/dbus-1/services"
        ".local/share/applications"
        ".local/share/systemd/user"
      ];
      denyRules = ''
        deny @{HOME}/bin/{,**} wklmx,
        deny @{HOME}/go/bin/{,**} wklmx,
        deny @{HOME}/.local/bin/{,**} wklmx,
        deny @{HOME}/.bin/{,**} wklmx,
        deny @{HOME}/.cargo/bin/{,**} wklmx,
        deny @{HOME}/.cargo/config{,.toml} wklmx,
        deny @{HOME}/.bun/bin/{,**} wklmx,
        deny @{HOME}/.cache/.bun/bin/{,**} wklmx,
        deny @{HOME}/.npm-global/bin/{,**} wklmx,
        deny @{HOME}/.local/share/pnpm/bin/{,**} wklmx,
        deny @{HOME}/.local/share/{dbus-1/services,applications,systemd/user}/{,**} wklmx,
        deny @{HOME}/.config/emacs/bin/{,**} wklmx,
        deny @{HOME}/.config/{fish,systemd/user,autostart,hypr,direnv}/{,**} wklmx,
        deny @{HOME}/.{bashrc,bash_profile,profile,zshrc,zshenv,zprofile} wklmx,
        deny @{HOME}/**/.git/{hooks/**,config,modules/**} wklmx,
        deny @{HOME}/**/.envrc wklmx,
      '';
      allowRules = ''
        owner @{HOME}/bin/{,**} rwk,
        owner @{HOME}/go/bin/{,**} rwk,
        owner @{HOME}/.local/bin/{,**} rwk,
      '';
    };

    # Block local privilege & sandbox escalation sockets/wrappers specific to nix-dots
    # (trusted-users = ["root" "@wheel"], determinate-nixd, libvirtd group, rootless podman, setuid wrappers).
    local-priv-esc = {
      homeRoots = [];
      denyRules = ''
        deny /nix/var/nix/daemon-socket/{,**} rwklmx,
        deny /nix/var/determinate/{,**} rwklmx,
        deny /run/libvirt/{,**} rwklmx,
        deny @{run}/user/[0-9]*/podman/{,**} rwklmx,
        deny /run/wrappers/bin/{sudo,su,pkexec,newgrp,mount,umount} rwklmx,
      '';
      allowRules = "";
    };
  };

  sensitiveGroupNames = builtins.attrNames sensitiveGroups;

  sensitiveAccessType = types.enum sensitiveGroupNames;

  attachModeType = types.enum [
    "path"
    "aa-exec"
  ];

  # Avoid bare `attach_disconnected` (unsafe path aliasing per apparmor.d(5)).
  disconnectedModeType = types.enum [
    "none"
    "ipc"
    "prefixed"
  ];

  serviceCapabilityType = types.enum [
    "network"
    "system-bus"
    "runtime-introspection"
    "usb"
    "unix"
    "tmp"
  ];

  applicationCapabilityType = types.enum [
    "desktop"
    "wayland"
    "x11"
    "gpu"
    "audio"
    "fonts"
    "network"
    "portal"
    "session-bus"
    "system-bus"
    "fuse"
    "shared-memory"
    "terminal"
    "runtime-introspection"
    "user-files-read"
    "user-files-write"
    "developer-exec"
  ];

  hasGlobChars = path:
    lib.any (ch: lib.hasInfix ch path) [
      "*"
      "?"
      "["
      "]"
      "{"
      "}"
    ];

  validRelativePath = path:
    path
    != ""
    && !(lib.hasPrefix "/" path)
    && !(lib.hasSuffix "/" path)
    && !(hasGlobChars path)
    && !(lib.elem ".." (lib.splitString "/" path))
    && !(lib.elem "" (lib.splitString "/" path));

  validHomePath = validRelativePath;

  validSystemBusPeer = peer:
    builtins.match "[A-Za-z_][A-Za-z0-9_-]*(\\.[A-Za-z_][A-Za-z0-9_-]*)+" peer != null;

  pathsOverlap = left: right:
    left == right || lib.hasPrefix "${left}/" right || lib.hasPrefix "${right}/" left;

  homePathHasUndeclaredSensitiveAccess = app: path:
    lib.any (
      group:
        !(lib.elem group app.sensitiveAccess)
        && lib.any (root: pathsOverlap path root) sensitiveGroups.${group}.homeRoots
    )
    sensitiveGroupNames;

  # Single alternation per store path compiles ~5x faster than per-suffix rules.
  closureMapRules = [
    "$path/{share/**,**.node,lib/**.so*,lib64/**.so*} mr"
  ];

  closureReadRules =
    [
      "$path{,/**} r"
    ]
    ++ closureMapRules;

  # Shared Home Manager & NixOS application submodule.
  applicationSubmodule = types.submodule ({name, ...}: {
    options = {
      enable = mkEnableOption "the nixdots-${name} enforce-mode AppArmor profile";

      attachMode = mkOption {
        type = attachModeType;
        default = "path";
        description = ''
          How this profile attaches:
          - "path": kernel attaches automatically by exact Nix store binary path(s).
          - "aa-exec": named profile with no global path attachment, invoked via `aa-run` or `bwrap-run --aa-profile`.
        '';
      };

      package = mkOption {
        type = types.nullOr types.package;
        default = null;
        description = "Primary package whose closure is granted read/mmap access (required for attachMode = \"path\").";
      };

      attachmentPackage = mkOption {
        type = types.nullOr types.package;
        default = null;
        description = "Optional package holding the real ELF executable when `package` is a symlinkJoin/makeWrapper derivation (e.g. zathura_core.bin). Defaults to `package`.";
      };

      executable = mkOption {
        type = types.str;
        default = "";
        description = "Relative path inside `attachmentPackage` (or `package`) for primary binary attachment (e.g. \"bin/resvg\" or \"bin/.rclone-wrapped\").";
      };

      extraAttachments = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "Additional relative executable paths inside `attachmentPackage` (or `package`) attached to this profile.";
      };

      closurePackages = mkOption {
        type = types.listOf types.package;
        default = [];
        description = "Additional package closures granted read/mmap access (e.g. plugins or helper tools).";
      };

      executionPackages = mkOption {
        type = types.listOf types.package;
        default = [];
        description = "Direct package outputs whose binaries this profile may execute with `ixr`.";
      };

      capabilities = mkOption {
        type = types.listOf applicationCapabilityType;
        default = [];
        description = "Composable host capabilities granted to this application profile.";
      };

      systemBusPeers = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "Well-known system D-Bus peer names allowed when system-bus capability is active.";
      };

      homePaths = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "Relative glob-free paths under @{HOME} granted owner rwk access (must not overlap undeclared sensitiveGroups).";
      };

      sensitiveAccess = mkOption {
        type = types.listOf sensitiveAccessType;
        default = [];
        description = "Sensitive boundary groups explicitly exempted from default deny (requires elevatedAccessRationale).";
      };

      elevatedAccessRationale = mkOption {
        type = types.str;
        default = "";
        description = "Required rationale whenever sensitiveAccess is non-empty or developer-exec capability is granted.";
      };

      disconnectedMode = mkOption {
        type = disconnectedModeType;
        default = "none";
        description = ''
          Handling of mount-namespace disconnected paths (never bare `attach_disconnected`):
          - "none": `flags=(mediate_deleted)` (default).
          - "ipc": `flags=(attach_disconnected.ipc,mediate_deleted)`.
          - "prefixed": `flags=(attach_disconnected.path=/apparmor-disconnected/nixdots-<name>,mediate_deleted)`.
        '';
      };

      disconnectedModeRationale = mkOption {
        type = types.str;
        default = "";
        description = "Required rationale when disconnectedMode != \"none\".";
      };

      wrapCommand = mkOption {
        type = types.bool;
        default = false;
        description = "For Home Manager attachMode = \"aa-exec\" profiles with a package+executable, also install a wrapper invoking aa-exec.";
      };

      extraRules = mkOption {
        type = types.lines;
        default = "";
        description = "Audited profile rules not covered by typed capabilities (requires extraRulesRationale).";
      };

      extraRulesRationale = mkOption {
        type = types.str;
        default = "";
        description = "Required rationale whenever extraRules is non-empty.";
      };
    };
  });

  serviceSubmodule = types.submodule ({name, ...}: {
    options = {
      enable = mkEnableOption "the nixdots-${name} enforce-mode AppArmor service profile";

      unit = mkOption {
        type = types.str;
        default = name;
        description = "Name of the NixOS systemd service (without .service) receiving AppArmorProfile=nixdots-${name}.";
      };

      packageRoots = mkOption {
        type = types.listOf types.package;
        default = [];
        description = "Packages whose runtime closures are granted read and mmap access.";
      };

      executionPackages = mkOption {
        type = types.listOf types.package;
        default = [];
        description = "Direct package outputs whose binaries this service may execute with `ixr`.";
      };

      etcReadPaths = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "Relative paths under /etc whose literal /etc/<path> AND canonical environment.etc.<path>.source store target are granted read access.";
      };

      extraStoreReadPaths = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "Additional explicit /nix/store path patterns granted read access (e.g. generated service configs not exposed via environment.etc).";
      };

      capabilities = mkOption {
        type = types.listOf serviceCapabilityType;
        default = [];
        description = "Composable host capabilities granted to this service profile.";
      };

      systemBusPeers = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "Well-known system D-Bus peer names allowed when system-bus capability is active.";
      };

      readOnlyPaths = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "AppArmor path expressions granted read access.";
      };

      readWritePaths = mkOption {
        type = types.listOf types.str;
        default = [];
        description = "AppArmor path expressions granted read/write/lock access.";
      };

      disconnectedMode = mkOption {
        type = disconnectedModeType;
        default = "none";
        description = "Handling of mount-namespace disconnected paths (never bare `attach_disconnected`).";
      };

      disconnectedModeRationale = mkOption {
        type = types.str;
        default = "";
        description = "Required rationale when disconnectedMode != \"none\".";
      };

      extraRules = mkOption {
        type = types.lines;
        default = "";
        description = "Audited profile rules not covered by typed fields (requires extraRulesRationale).";
      };

      extraRulesRationale = mkOption {
        type = types.str;
        default = "";
        description = "Required rationale whenever extraRules is non-empty.";
      };
    };
  });
in {
  inherit
    applicationCapabilityType
    applicationSubmodule
    attachModeType
    closureMapRules
    closureReadRules
    disconnectedModeType
    hasGlobChars
    homePathHasUndeclaredSensitiveAccess
    pathsOverlap
    sensitiveAccessType
    sensitiveGroupNames
    sensitiveGroups
    serviceCapabilityType
    serviceSubmodule
    validHomePath
    validRelativePath
    validSystemBusPeer
    ;
}
