# Pillar 1: Cross-Host System Invariants, Overlay Version-Guard Unit Tests,
# Substituter Hygiene, USB Rehearsal Safety, and Opt-In Cache-Server Verification.
{
  self,
  pkgs,
  variants,
}: let
  inherit (pkgs) lib;
  aevora = self.nixosConfigurations.aevora.config;
  zephyrus = self.nixosConfigurations.zephyrus.config;
  aevoraHm = aevora.home-manager.users.ahsan;
  zephyrusHm = zephyrus.home-manager.users.ahsan;
  aevoraNoAa = aevora.specialisation.no-apparmor.configuration;
  zephyrusNoAa = zephyrus.specialisation.no-apparmor.configuration;
  cacheServerCfg = variants.aevoraCacheServer.config;
  usbValidCfg = variants.aevoraUsbSynthetic.config;
  usbInvalidCfg = variants.aevoraUsbInvalidTarget.config;

  failedOf = cfg: map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);

  # Unit-test the `lib.versionOlder` no-downgrade guard in `overlays/default.nix`.
  overlay = import ../../../overlays;
  syntheticOlderPrev =
    pkgs
    // {
      brave = pkgs.hello // {version = "0.0.1";};
      brave-origin = pkgs.hello // {version = "0.0.1";};
    };
  syntheticNewerPrev =
    pkgs
    // {
      brave = pkgs.hello // {version = "9999.0.0";};
      brave-origin = pkgs.hello // {version = "9999.0.0";};
    };
  overlayAppliedOlder = overlay pkgs syntheticOlderPrev;
  overlayAppliedNewer = overlay pkgs syntheticNewerPrev;

  # Substituter hygiene checks (no dead cuda-maintainers 401 cache).
  aevoraSubs = aevora.nix.settings.substituters;
  aevoraKeys = aevora.nix.settings.trusted-public-keys;

  checks = {
    aevoraAssertionsClean = failedOf aevora == [];
    aevoraHmAssertionsClean = failedOf aevoraHm == [];
    zephyrusAssertionsClean = failedOf zephyrus == [];
    zephyrusHmAssertionsClean = failedOf zephyrusHm == [];
    aevoraNoAaAssertionsClean = failedOf aevoraNoAa == [];
    zephyrusNoAaAssertionsClean = failedOf zephyrusNoAa == [];
    aevoraGamingEnabled = aevora.nixDots.gaming.enable == true;
    zephyrusGamingDisabled = zephyrus.nixDots.gaming.enable == false;
    noDeadCudaCache = !(builtins.elem "https://cuda-maintainers.cachix.org" aevoraSubs);
    noDeadCudaKey = !(lib.any (lib.hasPrefix "cuda-maintainers.cachix.org-1:") aevoraKeys);
    lantianCachePresent = builtins.elem "https://cache.lantian.pub/lantian" aevoraSubs;
    substituterKeyParity = builtins.length aevoraSubs == builtins.length aevoraKeys;
    overlayUpgradesOlder = overlayAppliedOlder.brave.version != "0.0.1";
    overlayNeverDowngradesNewer = overlayAppliedNewer.brave.version == "9999.0.0";
    cacheServerDisabledByDefault = aevora.nixDots.nixCacheServer.enable == false;
    cacheServerVariantClean = failedOf cacheServerCfg == [];
    cacheServerEnablesHarmonia = cacheServerCfg.services.harmonia.cache.enable == true;
    cacheServerAddsBuilderUser = builtins.elem "nix-builder" cacheServerCfg.nix.settings.trusted-users;
    usbValidTargetClean = failedOf usbValidCfg == [];
    usbValidDisablesEfiVars = usbValidCfg.boot.loader.efi.canTouchEfiVariables == false;
    usbInvalidTargetRejected = failedOf usbInvalidCfg != [];
  };
in
  assert lib.assertMsg (builtins.all lib.id (builtins.attrValues checks))
  "System invariants contract failed: ${builtins.toJSON (checks
    // {
      aevoraFailed = failedOf aevora;
      aevoraHmFailed = failedOf aevoraHm;
      zephyrusFailed = failedOf zephyrus;
      zephyrusHmFailed = failedOf zephyrusHm;
      cacheServerFailed = failedOf cacheServerCfg;
      usbValidFailed = failedOf usbValidCfg;
    })}";
    pkgs.runCommandLocal "check-contract-system-invariants" {} ''
      cat > "$out" <<'EOF'
      ${builtins.toJSON checks}
      EOF
    ''
