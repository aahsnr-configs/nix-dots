# Pillar 1: Synthetic Phase-2 `agenix` Contract Prover.
# Proves right now (during Phase 1) that enabling every `nixDots.secrets.*` toggle on both
# `aevora` and `zephyrus` passes all assertions, locks down `mutableUsers` / `root`, points
# at `/persist/etc/ssh`, emits every `L+` tmpfiles symlink cleanly, and never collides with `home.file`.
{
  pkgs,
  variants,
}: let
  inherit (pkgs) lib;
  gitAccounts = ["configs" "personal" "work" "common" "halcyon"];

  auditHost = hostName: cfg: let
    hmCfg = cfg.home-manager.users.ahsan;
    failedSysAssertions = map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);
    failedHmAssertions = map (a: a.message) (builtins.filter (a: !a.assertion) hmCfg.assertions);
    rules = cfg.systemd.tmpfiles.rules;
    hasRule = needle: lib.any (r: lib.hasInfix needle r) rules;

    allGitSymlinksPresent =
      builtins.all (
        acct: hasRule "L+ /home/ahsan/.ssh/id_ed25519_aahsnr_${acct} - ahsan users - ${cfg.age.secrets."ssh-key-${acct}".path}"
      )
      gitAccounts;

    hmFileTargets = builtins.attrNames hmCfg.home.file;
    noHmSshCollision = !(builtins.any (acct: builtins.elem ".ssh/id_ed25519_aahsnr_${acct}" hmFileTargets) gitAccounts);
    noHmPluginSecretsCollision = !(builtins.elem ".config/antigravity/plugin-secrets.json" hmFileTargets);

    checks = {
      zeroSysAssertions = failedSysAssertions == [];
      zeroHmAssertions = failedHmAssertions == [];
      immutableUsers = cfg.users.mutableUsers == false;
      rootLocked = cfg.users.users.root.hashedPassword == "!";
      ahsanHashedPasswordWired = cfg.users.users.ahsan.hashedPasswordFile == cfg.age.secrets.ahsan-password.path;
      persistHostKeyIdentity =
        cfg.age.identityPaths
        == [
          "/persist/etc/age/host.key"
          "/persist/etc/ssh/ssh_host_ed25519_key"
        ];
      inherit allGitSymlinksPresent noHmSshCollision noHmPluginSecretsCollision;
      atuinKeySymlinkPresent = hasRule "L+ /home/ahsan/.local/share/atuin/key - ahsan users - ${cfg.age.secrets.atuin-key.path}";
      pluginSecretsSymlinkPresent = hasRule "L+ /home/ahsan/.config/antigravity/plugin-secrets.json - ahsan users - ${cfg.age.secrets.antigravity-plugin-secrets.path}";
      consensusApiKeyUserOnly = cfg.age.secrets.consensus-api-key.owner == "ahsan" && cfg.age.secrets.consensus-api-key.mode == "0400";
      consensusMcpAutoWired =
        (hmCfg.programs.antigravity-cli.mcpServers ? consensus)
        && lib.hasSuffix "/bin/consensus-mcp" (hmCfg.programs.antigravity-cli.mcpServers.consensus.command or "");
      piaCredentialsRootOnly = cfg.age.secrets.pia-credentials.owner == "root" && cfg.age.secrets.pia-credentials.mode == "0400";
      piaCredentialsWired = cfg.nixDots.vpn.pia.credentialsFile == cfg.age.secrets.pia-credentials.path;
      nixAccessTokensIncluded = lib.hasInfix "!include ${cfg.age.secrets.nix-access-tokens.path}" cfg.nix.extraOptions;
      auditdWatchesAgenix = lib.any (r: lib.hasInfix "-F dir=/run/agenix" r) cfg.security.audit.rules;
    };
  in
    assert lib.assertMsg checks.zeroSysAssertions
    "[${hostName}] Phase-2 agenix system assertions failed: ${builtins.toJSON failedSysAssertions}";
    assert lib.assertMsg checks.zeroHmAssertions
    "[${hostName}] Phase-2 agenix Home Manager assertions failed: ${builtins.toJSON failedHmAssertions}";
    assert lib.assertMsg (builtins.all lib.id (builtins.attrValues checks))
    "[${hostName}] Phase-2 agenix contract failed: ${builtins.toJSON checks}"; checks;

  reports = {
    aevora = auditHost "aevora" variants.aevoraPhase2Agenix.config;
    zephyrus = auditHost "zephyrus" variants.zephyrusPhase2Agenix.config;
  };
in
  pkgs.runCommandLocal "check-contract-phase2-agenix" {} ''
    cat > "$out" <<'EOF'
    ${builtins.toJSON reports}
    EOF
  ''
