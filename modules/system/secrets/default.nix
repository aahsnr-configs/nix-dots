# System-level agenix secrets management for nix-dots (aevora + zephyrus).
# Reference patterns: ryanbas21/nixos-configuration (in-repo secrets/) +
# ryan4yin/nix-config (host SSH identity on /persist for ephemeral root).
#
# Phase 1: `nixDots.secrets.enable` defaults to false so the flake evaluates cleanly
# before encrypted secrets/*.age files are created and tracked in Git.
# Phase 2: Run `post-install-setup` (see README.md "First boot") to encrypt secrets and enable this module.
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.secrets;

  hostAgeDir =
    if cfg.usePersistHostKey
    then "/persist/etc/age"
    else "/etc/age";
  hostAgeKey = "${hostAgeDir}/host.key";
  hostAgePub = "${hostAgeDir}/host.pub";

  gitAccounts = [
    "configs"
    "personal"
    "work"
    "common"
    "halcyon"
  ];

  # Decrypt SSH keys into /run/agenix/ (RAM-backed, always ready early in boot) and link
  # them into /home/ahsan/.ssh via systemd-tmpfiles AFTER /home mounts (prevents the Btrfs
  # @home mount on aevora from shadowing symlinks placed before local-fs.target).
  gitSshSecrets = builtins.listToAttrs (map (account: {
      name = "ssh-key-${account}";
      value = {
        file = ../../../secrets + "/ssh-key-${account}.age";
        owner = "ahsan";
        group = "users";
        mode = "0400";
      };
    })
    gitAccounts);

  gitSshTmpfiles =
    map (
      account: "L+ /home/ahsan/.ssh/id_ed25519_aahsnr_${account} - ahsan users - ${config.age.secrets."ssh-key-${account}".path}"
    )
    gitAccounts;
in {
  imports = [
    inputs.agenix.nixosModules.default
  ];

  options.nixDots.secrets = {
    enable = lib.mkEnableOption "agenix secret decryption (enable after creating and git-adding secrets/*.age)";

    usePersistHostKey = lib.mkEnableOption "read host post-quantum age identity from /persist/etc/age/host.key for ephemeral root";

    geminiApiKey.enable = lib.mkEnableOption "decrypt secrets/gemini-api-key.age to /run/agenix/gemini-api-key";

    nixAccessTokens.enable = lib.mkEnableOption "decrypt secrets/nix-access-tokens.age and include in nix.conf";

    atuinKey.enable = lib.mkEnableOption "decrypt secrets/atuin-key.age to /home/ahsan/.local/share/atuin/key";

    antigravityOauth.enable = lib.mkEnableOption "decrypt secrets/antigravity-oauth-token.age to /run/agenix/antigravity-oauth-token for first-boot GNOME Keyring seeding";

    antigravityAdc.enable = lib.mkEnableOption "decrypt secrets/antigravity-adc.age to /run/agenix/antigravity-adc for Google Cloud ADC / Vertex AI auth";

    antigravityPluginSecrets.enable = lib.mkEnableOption "decrypt secrets/antigravity-plugin-secrets.age to ~/.config/antigravity/plugin-secrets.json";

    consensusApiKey.enable = lib.mkEnableOption "decrypt secrets/consensus-api-key.age to /run/agenix/consensus-api-key for the Consensus MCP stdio proxy";

    piaCredentials.enable = lib.mkEnableOption "decrypt secrets/pia-credentials.age (PIA_USER= / PIA_PASS= lines) to /run/agenix/pia-credentials for the PIA VPN refresh service";
  };

  config = lib.mkMerge [
    {
      # Keep the agenix and age CLIs available on all hosts for editing/rekeying secrets
      # and direct script execution before a rebuild.
      environment.systemPackages = [
        inputs.agenix.packages.${pkgs.stdenv.hostPlatform.system}.default
        pkgs.age
      ];

      # On ephemeral-root hosts (aevora/zephyrus), point directly at /persist so agenix can
      # decrypt at boot without racing preservation's bind mounts. Uses the native post-quantum
      # ML-KEM-768+X25519 host identity first, keeping the Ed25519 SSH host key as a zero-lockout
      # fallback while migrating legacy .age files (age v1.4.0 emits zero warnings on PQ files).
      age.identityPaths =
        if cfg.usePersistHostKey
        then [
          "/persist/etc/age/host.key"
          "/persist/etc/ssh/ssh_host_ed25519_key"
        ]
        else [
          "/etc/age/host.key"
          "/etc/ssh/ssh_host_ed25519_key"
        ];

      # Automatically generate the host's native post-quantum age identity (ML-KEM-768+X25519)
      # on first boot/switch, matching sshd's host-key lifecycle (0400 private, 0644 public).
      system.activationScripts.nixdotsAgeHostKey = {
        deps = ["specialfs"];
        text = ''
          if [ ! -s "${hostAgeKey}" ]; then
            ${pkgs.coreutils}/bin/install -d -m 0755 -o root -g root "${hostAgeDir}"
            ${pkgs.age}/bin/age-keygen -o "${hostAgeKey}" 2>/dev/null
            ${pkgs.coreutils}/bin/chmod 0400 "${hostAgeKey}"
            ${pkgs.age}/bin/age-keygen -y "${hostAgeKey}" > "${hostAgePub}"
            ${pkgs.coreutils}/bin/chmod 0644 "${hostAgePub}"
          elif [ ! -s "${hostAgePub}" ]; then
            ${pkgs.age}/bin/age-keygen -y "${hostAgeKey}" > "${hostAgePub}"
            ${pkgs.coreutils}/bin/chmod 0644 "${hostAgePub}"
          fi
        '';
      };

      # Ensure ~/.ssh exists with strict permissions before agenix places key symlinks.
      systemd.tmpfiles.rules = [
        "d /home/ahsan/.ssh 0700 ahsan users -"
      ];
    }

    (lib.mkIf cfg.enable {
      system.activationScripts.agenixInstall.deps = lib.mkIf (!config.systemd.sysusers.enable) [
        "nixdotsAgeHostKey"
      ];

      # Declarative password management (required on ephemeral / where /etc/shadow resets on boot).
      users = {
        mutableUsers = lib.mkDefault false;
        users = {
          root.hashedPassword = lib.mkDefault "!";
          # Outrank a Phase-1 `hashedPasswordFile` in `hosts/<host>/configuration.nix`
          # so `contract-phase2-agenix` never conflicts while still allowing `lib.mkForce`.
          ahsan.hashedPasswordFile = lib.mkOverride 90 config.age.secrets.ahsan-password.path;
        };
      };

      age.secrets =
        {
          ahsan-password = {
            file = ../../../secrets/ahsan-password.age;
            owner = "root";
            mode = "0400";
          };
        }
        // gitSshSecrets;

      # Place ~/.ssh key symlinks after /home is mounted so they are never hidden by @home.
      systemd.tmpfiles.rules = gitSshTmpfiles;
    })

    (lib.mkIf (cfg.enable && cfg.geminiApiKey.enable) {
      age.secrets.gemini-api-key = {
        file = ../../../secrets/gemini-api-key.age;
        owner = "ahsan";
        group = "users";
        mode = "0400";
      };
    })

    (lib.mkIf (cfg.enable && cfg.nixAccessTokens.enable) {
      age.secrets.nix-access-tokens = {
        file = ../../../secrets/nix-access-tokens.age;
        owner = "ahsan";
        group = "users";
        mode = "0400";
      };

      nix.extraOptions = ''
        !include ${config.age.secrets.nix-access-tokens.path}
      '';
    })

    (lib.mkIf (cfg.enable && cfg.atuinKey.enable) {
      # Decrypt Atuin key to /run/agenix/atuin-key and symlink it into ~/.local/share/atuin/key
      # after /home mounts so ephemeral-root aevora never loses the symlink under @home.
      systemd.tmpfiles.rules = [
        "d /home/ahsan/.local 0755 ahsan users -"
        "d /home/ahsan/.local/share 0755 ahsan users -"
        "d /home/ahsan/.local/share/atuin 0700 ahsan users -"
        "L+ /home/ahsan/.local/share/atuin/key - ahsan users - ${config.age.secrets.atuin-key.path}"
      ];

      age.secrets.atuin-key = {
        file = ../../../secrets/atuin-key.age;
        owner = "ahsan";
        group = "users";
        mode = "0400";
      };
    })

    (lib.mkIf (cfg.enable && cfg.antigravityOauth.enable) {
      # Decrypted in RAM only; `antigravity-keyring-seed.service` imports it into GNOME Keyring
      # if no live OAuth token exists yet, avoiding broken read-only token refresh symlinks.
      age.secrets.antigravity-oauth-token = {
        file = ../../../secrets/antigravity-oauth-token.age;
        owner = "ahsan";
        group = "users";
        mode = "0400";
      };
    })

    (lib.mkIf (cfg.enable && cfg.antigravityAdc.enable) {
      age.secrets.antigravity-adc = {
        file = ../../../secrets/antigravity-adc.age;
        owner = "ahsan";
        group = "users";
        mode = "0400";
      };
    })

    (lib.mkIf (cfg.enable && cfg.antigravityPluginSecrets.enable) {
      # Place ~/.config/antigravity/plugin-secrets.json after /home mounts (ephemeral-root safe).
      systemd.tmpfiles.rules = [
        "d /home/ahsan/.config 0755 ahsan users -"
        "d /home/ahsan/.config/antigravity 0700 ahsan users -"
        "L+ /home/ahsan/.config/antigravity/plugin-secrets.json - ahsan users - ${config.age.secrets.antigravity-plugin-secrets.path}"
      ];

      age.secrets.antigravity-plugin-secrets = {
        file = ../../../secrets/antigravity-plugin-secrets.age;
        owner = "ahsan";
        group = "users";
        mode = "0400";
      };
    })

    (lib.mkIf (cfg.enable && cfg.consensusApiKey.enable) {
      age.secrets.consensus-api-key = {
        file = ../../../secrets/consensus-api-key.age;
        owner = "ahsan";
        group = "users";
        mode = "0400";
      };
    })

    (lib.mkIf (cfg.enable && cfg.piaCredentials.enable) {
      # Root-only: read by pia-refresh@.service through systemd LoadCredential (never user-readable).
      age.secrets.pia-credentials = {
        file = ../../../secrets/pia-credentials.age;
        owner = "root";
        group = "root";
        mode = "0400";
      };
    })
  ];
}
