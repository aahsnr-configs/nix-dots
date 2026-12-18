# Built-in enforce-only CLI and named aa-exec AppArmor profiles for nix-dots.
{
  lib,
  pkgs,
  ...
}: let
  # Distinct store path from raw `pkgs.unzip` so kernel path-attachment confines
  # interactive/Yazi usage without intercepting `nix-daemon` sandboxed builds.
  unzipConfined = pkgs.runCommandLocal "unzip-confined-${pkgs.unzip.version}" {} ''
    cp -a ${pkgs.unzip} "$out"
  '';
in {
  nixDots.apparmor.applications = {
    # Default enabled (read-only PDF metadata inspector, zero network, zero writes).
    poppler-info = {
      enable = lib.mkDefault true;
      attachMode = "path";
      package = pkgs.poppler-utils;
      executable = "bin/pdfinfo";
      capabilities = [
        "terminal"
        "user-files-read"
      ];
      extraRules = ''
        deny /tmp/{,**} wklmx,
        deny /var/tmp/{,**} wklmx,
      '';
      extraRulesRationale = "pdfinfo only reads PDF metadata and prints to stdout; denying /tmp and /var/tmp writes keeps it strictly read-only.";
    };

    # Default enabled (PDF text/image extractors, zero network, fontconfig + Yazi preview cache).
    poppler-utils = {
      enable = lib.mkDefault true;
      attachMode = "path";
      package = pkgs.poppler-utils;
      executable = "bin/pdftotext";
      extraAttachments = [
        "bin/pdftoppm"
        "bin/pdfimages"
      ];
      capabilities = [
        "terminal"
        "fonts"
        "user-files-read"
        "user-files-write"
      ];
      homePaths = [
        ".cache/yazi"
        ".local/cache/yazi"
        ".cache/fontconfig"
      ];
    };

    # Default enabled (SVG renderer used in terminal & Yazi previews, zero network).
    resvg = {
      enable = lib.mkDefault true;
      attachMode = "path";
      package = pkgs.resvg;
      executable = "bin/resvg";
      capabilities = [
        "terminal"
        "fonts"
        "user-files-read"
        "user-files-write"
      ];
      homePaths = [
        ".cache/yazi"
        ".local/cache/yazi"
        ".cache/fontconfig"
      ];
    };

    # Default enabled (read-only libmagic file classifier used by CLI & Yazi previews).
    # Permits reading arbitrary non-secret paths (/etc, ~/.config, /run/media, ~/Downloads)
    # while hard-denying all 15 sensitiveGroups, /etc/shadow, host SSH keys, ALL writes, exec, and network.
    file = {
      enable = lib.mkDefault true;
      attachMode = "path";
      package = pkgs.file;
      executable = "bin/file";
      capabilities = [
        "terminal"
      ];
      extraRules = ''
        / r,
        /** r,
        deny /tmp/{,**} wklmx,
        deny /var/tmp/{,**} wklmx,
        deny /etc/shadow rwklmx,
        deny /etc/gshadow rwklmx,
        deny /etc/ssh/*_key rwklmx,
      '';
      extraRulesRationale = "file(1) is invoked by Yazi and users across /etc, ~/.config, /run/media, and /tmp; broad read-only /** r combined with explicit zero-write, zero-network, zero-exec, and secret denials keeps desktop workflows seamless while neutralizing libmagic RCE.";
    };

    # Default enabled (offline .zip archive extractor/inspector, zero network).
    unzip = {
      enable = lib.mkDefault true;
      attachMode = "path";
      package = unzipConfined;
      executable = "bin/unzip";
      extraAttachments = [
        "bin/zipinfo"
      ];
      capabilities = [
        "terminal"
        "user-files-read"
        "user-files-write"
      ];
      homePaths = [
        ".cache/yazi"
        ".local/cache/yazi"
      ];
    };

    # Default enabled (offline 7z/tar/iso extractor; attaches to real C++ ELFs in pkgs.p7zip.lib).
    p7zip = {
      enable = lib.mkDefault true;
      attachMode = "path";
      package = pkgs.p7zip;
      attachmentPackage = pkgs.p7zip.lib;
      executable = "lib/p7zip/7z";
      extraAttachments = [
        "lib/p7zip/7za"
        "lib/p7zip/7zr"
      ];
      capabilities = [
        "terminal"
        "user-files-read"
        "user-files-write"
      ];
      homePaths = [
        ".cache/yazi"
        ".local/cache/yazi"
      ];
    };

    # Default enabled (offline Microsoft CAB extractor used by Zsh extract(), zero network).
    cabextract = {
      enable = lib.mkDefault true;
      attachMode = "path";
      package = pkgs.cabextract;
      executable = "bin/cabextract";
      capabilities = [
        "terminal"
        "user-files-read"
        "user-files-write"
      ];
    };

    # Default enabled named profile (no global path attachment) for stacking with `bwrap-run --aa-profile`.
    bwrap-offline-parser = {
      enable = lib.mkDefault true;
      attachMode = "aa-exec";
      capabilities = [
        "terminal"
        "fonts"
        "user-files-read"
      ];
      disconnectedMode = "prefixed";
      disconnectedModeRationale = "bwrap --dev /dev places host /dev/pts/* stdin/stdout/stderr FDs in a disconnected devpts namespace; prefixed attachment isolates them under /apparmor-disconnected/nixdots-bwrap-offline-parser without host path aliasing.";
      extraRules = ''
        # Inherited host terminal FDs inside bwrap's isolated /dev mount namespace.
        /apparmor-disconnected/nixdots-bwrap-offline-parser/[0-9]* rw,
        /apparmor-disconnected/nixdots-bwrap-offline-parser/{,dev/}pts/[0-9]* rw,

        # Allow executing any Nix-installed parser inside the bwrap sandbox while keeping confinement.
        /nix/store/** r,
        /nix/store/** mr,
        /nix/store/*/{bin,libexec,lib,lib64}/** ixr,
        /run/current-system/sw/** r,
        /run/current-system/sw/bin/** ixr,
        /etc/profiles/per-user/** r,
        /etc/profiles/per-user/*/bin/** ixr,
        /etc/{passwd,group,nsswitch.conf,localtime,zoneinfo/**,ssl/**,static/**,fonts/**} r,

        # Ephemeral bwrap tmpfs home & scratch space.
        owner /home/sandbox/ rwk,
        owner /home/sandbox/** rwk,
        owner @{PROC}/@{pid}/{,**} r,
      '';
      extraRulesRationale = "Named offline parser profile for `bwrap-run --aa-profile nixdots-bwrap-offline-parser`: permits Nix store parser execution, ephemeral /home/sandbox writes, and prefixed devpts stdio while denying all networking and all 15 sensitiveGroups.";
    };

    # Default enabled named profile for `aa-run ai-agent-restricted -- <agent>`.
    ai-agent-restricted = {
      enable = lib.mkDefault true;
      attachMode = "aa-exec";
      capabilities = [
        "network"
        "terminal"
        "runtime-introspection"
        "user-files-read"
        "user-files-write"
        "developer-exec"
      ];
      sensitiveAccess = [
        "llm-credentials"
        "forge-auth"
      ];
      elevatedAccessRationale = "Permits AI CLI agents to invoke host dev toolchains and use their own OAuth/API tokens (llm-credentials, forge-auth) while hard-denying SSH keys, agenix, keyring, rclone, Bitwarden, GPG, ~/Git/**/.env*, persistence surfaces (~/bin, ~/go/bin, .git/hooks, .envrc), nix-dots writes, and local privilege escalation sockets.";
    };

    # Opt-in: standalone HTTP/HTTPS/FTP downloader (direct ELF binary).
    wget = {
      enable = lib.mkDefault false;
      attachMode = "path";
      package = pkgs.wget;
      executable = "bin/wget";
      capabilities = [
        "network"
        "terminal"
        "user-files-read"
        "user-files-write"
      ];
      homePaths = [
        ".wget-hsts"
      ];
    };

    # Opt-in: pure read-only JSON filter (opt-in because scripts may legitimately pipe ~/.config/* JSON).
    jq = {
      enable = lib.mkDefault false;
      attachMode = "path";
      package = lib.getBin pkgs.jq;
      executable = "bin/jq";
      capabilities = [
        "terminal"
        "user-files-read"
      ];
      extraRules = ''
        deny /tmp/{,**} wklmx,
        deny /var/tmp/{,**} wklmx,
      '';
      extraRulesRationale = "jq writes only to stdout; denying /tmp and /var/tmp writes keeps jq strictly read-only.";
    };

    # Opt-in: offline ImageMagick binary (bin/magick backs convert/identify/mogrify symlinks).
    imagemagick = {
      enable = lib.mkDefault false;
      attachMode = "path";
      package = pkgs.imagemagick;
      executable = "bin/magick";
      capabilities = [
        "terminal"
        "fonts"
        "user-files-read"
        "user-files-write"
      ];
      homePaths = [
        ".cache/yazi"
        ".local/cache/yazi"
        ".cache/fontconfig"
        ".config/ImageMagick"
      ];
    };

    # Opt-in: FFmpeg/FFprobe media transcoder & thumbnailer (with GPU + network for streams).
    ffmpeg = {
      enable = lib.mkDefault false;
      attachMode = "path";
      package = lib.getBin pkgs.ffmpeg;
      executable = "bin/ffmpeg";
      extraAttachments = [
        "bin/ffprobe"
      ];
      capabilities = [
        "terminal"
        "fonts"
        "gpu"
        "network"
        "runtime-introspection"
        "user-files-read"
        "user-files-write"
      ];
      homePaths = [
        ".cache/yazi"
        ".local/cache/yazi"
        ".cache/fontconfig"
      ];
    };
  };
}
