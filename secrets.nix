# Public post-quantum age (ML-KEM-768 + X25519) recipient keys for agenix
# (safe to commit; private keys NEVER go here).
# Generate keys with `age-keygen` (age v1.4.0+ defaults to post-quantum `age1pq1...`).
let
  # Offline recovery / admin PQ age public key (keep ~/.config/age/admin-pq.key in Bitwarden / offline backup).
  admin = "age1pq1REPLACE_WITH_ADMIN_RECOVERY_PQ_PUBKEY";

  # Host PQ age public keys (/persist/etc/age/host.pub on both aevora and zephyrus).
  aevora = "age1pq1REPLACE_WITH_AEVORA_HOST_PQ_PUBKEY";
  zephyrus = "age1pq1REPLACE_WITH_ZEPHYRUS_HOST_PQ_PUBKEY";

  allSystems = [
    admin
    aevora
    zephyrus
  ];
in {
  # Required for ephemeral root (/) on aevora and zephyrus (users.users.ahsan.hashedPasswordFile)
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
