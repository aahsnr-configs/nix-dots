# Public SSH recipient keys for agenix (safe to commit; private keys NEVER go here).
# See docs/Instructions.md (Section 3) for how to populate these keys and encrypt secrets/*.age.
let
  # Offline recovery / admin SSH key (keep private key in your password manager / offline backup).
  admin = "ssh-ed25519 REPLACE_WITH_ADMIN_RECOVERY_PUBKEY admin@recovery";

  # Host SSH public keys (/persist/etc/ssh/ssh_host_ed25519_key.pub on aevora,
  # /etc/ssh/ssh_host_ed25519_key.pub on zephyrus).
  aevora = "ssh-ed25519 REPLACE_WITH_AEVORA_HOST_PUBKEY root@aevora";
  zephyrus = "ssh-ed25519 REPLACE_WITH_ZEPHYRUS_HOST_PUBKEY root@zephyrus";

  allSystems = [
    admin
    aevora
    zephyrus
  ];
in {
  # Required for ephemeral root (/) on aevora (users.users.ahsan.hashedPasswordFile)
  "secrets/ahsan-password.age".publicKeys = allSystems;

  # Multi-account GitHub Ed25519 SSH private keys (from git-setup v7.0.0)
  "secrets/ssh-key-configs.age".publicKeys = allSystems;
  "secrets/ssh-key-personal.age".publicKeys = allSystems;
  "secrets/ssh-key-work.age".publicKeys = allSystems;
  "secrets/ssh-key-common.age".publicKeys = allSystems;
  "secrets/ssh-key-halcyon.age".publicKeys = allSystems;

  # Optional secrets (gated by nixDots.secrets.<name>.enable)
  "secrets/gemini-api-key.age".publicKeys = allSystems;
  "secrets/nix-access-tokens.age".publicKeys = allSystems;
  "secrets/atuin-key.age".publicKeys = allSystems;
  "secrets/antigravity-oauth-token.age".publicKeys = allSystems;
  "secrets/antigravity-adc.age".publicKeys = allSystems;
  "secrets/antigravity-plugin-secrets.age".publicKeys = allSystems;
  "secrets/pia-credentials.age".publicKeys = allSystems;
}
