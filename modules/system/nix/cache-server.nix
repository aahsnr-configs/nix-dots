# Opt-in post-install private Nix binary cache (Harmonia) and SSH remote builder.
# Plain-English summary:
# - Disabled by default so pre-install and laptop hosts stay lean.
# - Once `aevora` (Raptor Lake desktop) is installed on bare metal, enabling this module
#   lets `aevora` sign and serve its `/nix/store` over LAN/Tailscale to `zephyrus` and
#   Live ISOs with zero cloud cache cost and full private unfree-package safety.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.nixCacheServer;
in {
  options.nixDots.nixCacheServer = {
    enable = lib.mkEnableOption "private Harmonia binary cache and remote-builder server";

    bindAddress = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1";
      description = "Address Harmonia listens on (bind to Tailscale IP or reverse-proxy behind TLS).";
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 5000;
      description = "TCP port Harmonia serves the signed Nix binary cache on.";
    };

    signKeyPaths = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = ["/persist/etc/nix/cache-priv-key.pem"];
      description = "Private Nix signing key paths read by Harmonia (generate with `nix-store --generate-binary-cache-key`).";
    };

    openFirewall = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Open `port` on the host firewall (keep false if exposed strictly over Tailscale or localhost reverse proxy).";
    };

    remoteBuilder = {
      enable = lib.mkEnableOption "dedicated SSH remote-builder user (`nix-builder`) for LAN/Tailscale builds";

      authorizedKeys = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [];
        description = "SSH public keys allowed to dispatch `ssh-ng://nix-builder@<host>` Nix builds.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.signKeyPaths != [];
        message = "nixDots.nixCacheServer.signKeyPaths must contain at least one signing key path.";
      }
      {
        assertion = (!cfg.remoteBuilder.enable) || (cfg.remoteBuilder.authorizedKeys != []);
        message = "nixDots.nixCacheServer.remoteBuilder.authorizedKeys must be non-empty when remoteBuilder is enabled.";
      }
    ];

    services.harmonia.cache = {
      enable = true;
      inherit (cfg) signKeyPaths;
      settings = {
        bind = "${cfg.bindAddress}:${toString cfg.port}";
        priority = 30;
      };
    };

    networking.firewall.allowedTCPPorts = lib.mkIf cfg.openFirewall [cfg.port];

    users.users.nix-builder = lib.mkIf cfg.remoteBuilder.enable {
      isSystemUser = true;
      group = "nix-builder";
      shell = pkgs.bash;
      openssh.authorizedKeys.keys = cfg.remoteBuilder.authorizedKeys;
    };

    users.groups.nix-builder = lib.mkIf cfg.remoteBuilder.enable {};

    nix.settings.trusted-users = lib.mkIf cfg.remoteBuilder.enable ["nix-builder"];

    # Allow `nix-builder` to log in alongside `ahsan` when remoteBuilder is opted in
    # (OpenSSH requires BOTH AllowUsers and AllowGroups to match when both are set).
    services.openssh.settings = lib.mkIf cfg.remoteBuilder.enable {
      AllowUsers = ["nix-builder"];
      AllowGroups = ["nix-builder"];
    };
  };
}
