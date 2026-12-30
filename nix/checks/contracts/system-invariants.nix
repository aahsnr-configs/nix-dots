# Pillar 1: Cross-Host System Invariants, Overlay Version-Guard Unit Tests,
# Substituter Hygiene, USB Rehearsal Safety, and Opt-In Cache-Server Verification.
{
  inputs,
  self,
  pkgs,
  variants,
}: let
  inherit (pkgs) lib;
  system = pkgs.stdenv.hostPlatform.system;
  hyprlandPkgs = inputs.hyprland.inputs.nixpkgs.legacyPackages.${system};
  upstreamHyprland = inputs.hyprland.packages.${system}.hyprland;
  upstreamXdph = inputs.hyprland.packages.${system}.xdg-desktop-portal-hyprland;
  upstreamHyprcursor =
    (hyprlandPkgs.extend inputs.hyprland.overlays.hyprland-packages).hyprcursor;
  hyprlandOrig = (builtins.fromJSON (builtins.readFile ../../../flake.lock)).nodes.hyprland.original;
  aevora = self.nixosConfigurations.aevora.config;
  zephyrus = self.nixosConfigurations.zephyrus.config;
  aevoraPkgs = self.nixosConfigurations.aevora.pkgs;
  zephyrusPkgs = self.nixosConfigurations.zephyrus.pkgs;
  aevoraHm = aevora.home-manager.users.ahsan;
  zephyrusHm = zephyrus.home-manager.users.ahsan;
  aevoraNoAa = aevora.specialisation.no-apparmor.configuration;
  zephyrusNoAa = zephyrus.specialisation.no-apparmor.configuration;
  cacheServerCfg = variants.aevoraCacheServer.config;
  usbValidCfg = variants.aevoraUsbSynthetic.config;
  usbInvalidCfg = variants.aevoraUsbInvalidTarget.config;

  failedOf = cfg: map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);

  # Substituter hygiene checks (no dead cuda-maintainers 401 cache; deduplicated on both hosts).
  aevoraSubs = aevora.nix.settings.substituters;
  aevoraKeys = aevora.nix.settings.trusted-public-keys;
  zephyrusSubs = zephyrus.nix.settings.substituters;
  zephyrusKeys = zephyrus.nix.settings.trusted-public-keys;

  hasStrictBootMask = opts:
    builtins.elem "umask=0077" opts
    || (builtins.elem "fmask=0077" opts && builtins.elem "dmask=0077" opts);

  checks = {
    aevoraAssertionsClean = failedOf aevora == [];
    aevoraHmAssertionsClean = failedOf aevoraHm == [];
    zephyrusAssertionsClean = failedOf zephyrus == [];
    zephyrusHmAssertionsClean = failedOf zephyrusHm == [];
    aevoraNoAaAssertionsClean = failedOf aevoraNoAa == [];
    zephyrusNoAaAssertionsClean = failedOf zephyrusNoAa == [];
    aevoraGamingEnabled =
      aevora.nixDots.gaming.enable
      == true
      && aevora.services.scx-loader.enable == false;
    zephyrusGamingEnabled =
      zephyrus.nixDots.gaming.enable
      == true
      && zephyrus.services.scx-loader.enable == false
      && zephyrus.nixDots.gaming.inputRemapper.enable == true
      && zephyrus.nixDots.gaming.lact.enable == false
      && zephyrus.nixDots.gaming.peripherals.openRgb == false;
    btrfsWritebackBounded =
      aevora.boot.kernel.sysctl."vm.dirty_background_bytes"
      == 67108864
      && aevora.boot.kernel.sysctl."vm.dirty_bytes" == 268435456
      && zephyrus.boot.kernel.sysctl."vm.dirty_background_bytes" == 67108864
      && zephyrus.boot.kernel.sysctl."vm.dirty_bytes" == 268435456;
    zephyrusBootLimitParity = zephyrus.boot.loader.systemd-boot.configurationLimit == 30;
    zephyrusBeesdAcOnly = zephyrus.systemd.services."beesd@root".unitConfig.ConditionACPower == true;
    aevoraBootMaskStrict = hasStrictBootMask aevora.fileSystems."/boot".options;
    zephyrusBootMaskStrict = hasStrictBootMask zephyrus.fileSystems."/boot".options;
    usbBootMaskStrict = hasStrictBootMask usbValidCfg.fileSystems."/boot".options;
    aevoraStrictDot = aevora.services.resolved.settings.Resolve.DNSOverTLS == "true";
    zephyrusOpportunisticDot = zephyrus.services.resolved.settings.Resolve.DNSOverTLS == "opportunistic";
    zephyrusCaptivePortalDomainsCleared = zephyrus.services.resolved.settings.Resolve.Domains == [];
    zephyrusSshClosedOnRoaming =
      zephyrus.nixDots.firewall.ssh.enable
      == false
      && zephyrus.services.openssh.listenAddresses
      == [
        {
          addr = "127.0.0.1";
          port = 47;
        }
      ];
    zephyrusLidAcSuspendThenHibernate =
      zephyrus.services.logind.settings.Login.HandleLidSwitchExternalPower == "suspend-then-hibernate";
    zephyrusSameKernelAndNvidiaAsAevora =
      zephyrus.boot.kernelPackages.kernel.version
      == aevora.boot.kernelPackages.kernel.version
      && zephyrus.hardware.nvidia.package.version == aevora.hardware.nvidia.package.version
      && zephyrus.hardware.nvidia.open == aevora.hardware.nvidia.open;
    aevoraUsesTunedPpd = aevora.services.tuned.enable == true && aevora.services.tuned.ppdSupport == true && aevora.services.power-profiles-daemon.enable == false;
    zephyrusUsesPpdNotTuned = zephyrus.services.tuned.enable == false && zephyrus.services.power-profiles-daemon.enable == true;
    zephyrusGreetdKeyringEnabled = zephyrus.security.pam.services.greetd.enableGnomeKeyring == true;
    zephyrusAutoUpgradeAcOnly = zephyrus.systemd.services.nixos-upgrade.unitConfig.ConditionACPower == true;
    aevoraWeeklyUpdateWired =
      aevora.nixDots.weeklyUpdate.enable
      == true
      && aevora.system.autoUpgrade.enable == false
      && aevora.systemd.timers.nixos-weekly-update.timerConfig.OnCalendar == "Tue *-*-* 13:00:00 Asia/Dhaka"
      && aevora.systemd.timers.nixos-weekly-update.timerConfig.Persistent == true
      && aevora.nixDots.weeklyUpdate.missedPolicy == "run"
      && aevora.systemd.services.nixos-weekly-update.serviceConfig.CPUSchedulingPolicy == "idle"
      && aevora.systemd.services.nixos-weekly-update.serviceConfig.IOSchedulingClass == "idle"
      && (aevora.systemd.user.services ? nixos-weekly-update-notify)
      && (aevora.systemd.user.paths ? nixos-weekly-update-notify)
      && zephyrus.nixDots.weeklyUpdate.enable == false;
    zephyrusSessionEnvPinsAmdIgpu =
      (zephyrus.environment.sessionVariables.AQ_DRM_DEVICES or "")
      == "/dev/dri/amd-igpu:/dev/dri/nvidia-dgpu";
    # Use splitString instead of lib.hasInfix to avoid Nix std::regex stack overflow on large hyprland.lua.
    zephyrusHyprlandPinsAmdIgpu =
      builtins.length (lib.splitString "/dev/dri/amd-igpu:/dev/dri/nvidia-dgpu" (
        builtins.unsafeDiscardStringContext zephyrusHm.xdg.configFile."hypr/hyprland.lua".text
      ))
      > 1;
    zephyrusXdgUserDirsClean = !(lib.hasInfix "XDG_XDG_" zephyrusHm.xdg.configFile."user-dirs.dirs".text);
    noOpencodeConfigured =
      !aevoraHm.programs.opencode.enable
      && !zephyrusHm.programs.opencode.enable
      && !(lib.any (p: lib.hasPrefix "opencode" (p.pname or p.name or "")) aevoraHm.home.packages)
      && !(lib.any (p: lib.hasPrefix "opencode" (p.pname or p.name or "")) zephyrusHm.home.packages);
    antigravitySurgicalOverlayActive =
      (aevoraPkgs ? antigravity)
      && (aevoraPkgs ? antigravity-cli)
      && !(aevoraPkgs ? antigravity-sdk)
      && (zephyrusPkgs ? antigravity)
      && (zephyrusPkgs ? antigravity-cli)
      && !(zephyrusPkgs ? antigravity-sdk)
      && aevoraHm.programs.antigravity-cli.package.outPath == aevoraPkgs.antigravity-cli.outPath
      && zephyrusHm.programs.antigravity-cli.package.outPath == zephyrusPkgs.antigravity-cli.outPath
      && !aevoraHm.programs.antigravity.enable
      && !zephyrusHm.programs.antigravity.enable;
    kilocodeAndMcpNixosWired =
      aevoraHm.programs.mcp.enable
      && zephyrusHm.programs.mcp.enable
      && aevoraHm.programs.antigravity-cli.enableMcpIntegration
      && zephyrusHm.programs.antigravity-cli.enableMcpIntegration
      && (aevoraHm.programs.antigravity-cli.mcpServers ? nixos)
      && (zephyrusHm.programs.antigravity-cli.mcpServers ? nixos)
      && (aevoraHm.home.sessionVariables ? KILO_CONFIG)
      && (zephyrusHm.home.sessionVariables ? KILO_CONFIG)
      && lib.any (p: (p.pname or "") == "kilocode-cli") aevoraHm.home.packages
      && lib.any (p: (p.pname or "") == "kilocode-cli") zephyrusHm.home.packages
      && !(lib.any (p: (p.pname or "") == "mcp-nixos") aevoraHm.home.packages)
      && !(lib.any (p: (p.pname or "") == "mcp-nixos") zephyrusHm.home.packages)
      && lib.hasSuffix "/bin/uvx" aevoraHm.programs.mcp.servers.nixos.command
      && lib.hasSuffix "/bin/uvx" zephyrusHm.programs.mcp.servers.nixos.command
      && lib.any (p: (p.pname or "") == "pdfvision") aevoraHm.home.packages
      && lib.any (p: (p.pname or "") == "pdfvision") zephyrusHm.home.packages;
    noStylixRiverWarning =
      !(lib.any (lib.hasInfix "stylix.targets.river.enable") aevoraHm.warnings)
      && !(lib.any (lib.hasInfix "stylix.targets.river.enable") zephyrusHm.warnings);
    desktopSystemdOptionAAndRunapp =
      aevoraHm.wayland.windowManager.hyprland.systemd.enable
      == true
      && zephyrusHm.wayland.windowManager.hyprland.systemd.enable == true
      && aevoraHm.programs.noctalia.systemd.enable == true
      && zephyrusHm.programs.noctalia.systemd.enable == true
      && (aevoraHm.programs.noctalia.settings.shell.launch_apps_as_systemd_services or false) == true
      && (zephyrusHm.programs.noctalia.settings.shell.launch_apps_as_systemd_services or false) == true
      && !(aevoraHm.programs.noctalia.settings.shell ? launch_apps_custom_command)
      && !(zephyrusHm.programs.noctalia.settings.shell ? launch_apps_custom_command)
      && (aevoraHm.systemd.user.services ? pyprland)
      && (zephyrusHm.systemd.user.services ? pyprland)
      && (aevoraHm.systemd.user.services ? hyprswhkd)
      && (zephyrusHm.systemd.user.services ? hyprswhkd)
      && (aevoraHm.xdg.configFile ? "hyprswhkd/hyprswhkdrc")
      && (zephyrusHm.xdg.configFile ? "hyprswhkd/hyprswhkdrc")
      && lib.any (p: lib.hasPrefix "hyprswhkd" (p.name or "")) aevoraHm.home.packages
      && lib.any (p: lib.hasPrefix "hyprswhkd" (p.name or "")) zephyrusHm.home.packages
      && aevoraHm.services.udiskie.enable == true
      && zephyrusHm.services.udiskie.enable == true
      && aevoraHm.services.network-manager-applet.enable == true
      && zephyrusHm.services.network-manager-applet.enable == true
      && lib.any (p: lib.hasPrefix "runapp" (p.name or "")) aevoraHm.home.packages
      && lib.any (p: lib.hasPrefix "runapp" (p.name or "")) zephyrusHm.home.packages
      && builtins.length (lib.splitString "hypr-sync-session-env" (
        builtins.unsafeDiscardStringContext aevoraHm.xdg.configFile."hypr/hyprland.lua".text
      ))
      > 1
      && builtins.length (lib.splitString "hypr-sync-session-env" (
        builtins.unsafeDiscardStringContext zephyrusHm.xdg.configFile."hypr/hyprland.lua".text
      ))
      > 1
      && builtins.length (lib.splitString "runapp --slice=app.slice -- " (
        builtins.unsafeDiscardStringContext aevoraHm.xdg.configFile."hyprswhkd/hyprswhkdrc".text
      ))
      > 1
      && builtins.length (lib.splitString "runapp --slice=app.slice -- " (
        builtins.unsafeDiscardStringContext zephyrusHm.xdg.configFile."hyprswhkd/hyprswhkdrc".text
      ))
      > 1;
    aevoraZshRebuildAliasScoped =
      (aevoraHm.programs.zsh.shellAliases.nrs or "")
      == "nixos-rebuild switch --sudo --flake ~/nix-dots#aevora"
      && !(zephyrusHm.programs.zsh.shellAliases ? nrs);
    dotNameserversHaveSni = aevora.networking.nameservers != [] && builtins.all (lib.hasInfix "#") aevora.networking.nameservers;
    dotRoutingDomainGlobal = aevora.services.resolved.settings.Resolve.Domains == ["~."];
    resolvedDnssecUpstreamValidated = aevora.services.resolved.settings.Resolve.DNSSEC == "false";
    nmGlobalPrivacyDefaults =
      aevora.networking.networkmanager.settings.connection."ipv6.ip6-privacy"
      == 2
      && aevora.networking.networkmanager.settings.connection."connection.mdns" == 0
      && aevora.networking.networkmanager.settings.connection."connection.llmnr" == 0;
    nmVpnDnsFanoutDispatcher = aevora.networking.networkmanager.dispatcherScripts != [];
    zephyrusWifiPrivacy =
      zephyrus.networking.networkmanager.wifi.macAddress
      == "stable"
      && zephyrus.networking.networkmanager.settings.connection."ipv4.dhcp-send-hostname" == 0
      && zephyrus.networking.networkmanager.settings.connection."ipv6.dhcp-send-hostname" == 0;
    nmVpnDotExempt = aevora.networking.networkmanager.settings."connection-vpn-dot"."connection.dns-over-tls" == 0;
    opensshFirewallClosed = aevora.services.openssh.openFirewall == false && zephyrus.services.openssh.openFirewall == false;
    opensshHardened10 =
      aevora.services.openssh.settings.AuthenticationMethods
      == "publickey"
      && aevora.services.openssh.settings.DisableForwarding == true
      && lib.hasInfix "authfail:15s" aevora.services.openssh.settings.PerSourcePenalties;
    avahiFirewallScoped =
      aevora.services.avahi.openFirewall
      == false
      && builtins.elem "wgpia0" aevora.services.avahi.settings.server.deny-interfaces
      && lib.hasInfix "LAN mDNS IPv4" aevora.networking.firewall.extraInputRules;
    virbr0NotTrusted = !(builtins.elem "virbr0" aevora.networking.firewall.trustedInterfaces) && !(builtins.elem "virbr0" zephyrus.networking.firewall.trustedInterfaces);
    virbr0LeastPrivilege =
      aevora.networking.firewall.interfaces."virbr0".allowedUDPPorts
      == [53 67 547]
      && aevora.networking.firewall.interfaces."virbr0".allowedTCPPorts == [53];
    firewallFilterForwardEnabled = aevora.networking.firewall.filterForward == true && zephyrus.networking.firewall.filterForward == true;
    firewallStealthDrop = aevora.networking.firewall.rejectPackets == false && zephyrus.networking.firewall.rejectPackets == false;
    aevoraEgressDnsGuardEnabled = aevora.nixDots.firewall.egressDnsGuard.enable == true && aevora.networking.nftables.tables ? "nixdots-egress";
    egressDotGuardPinned = lib.hasInfix "output-dot-guard" aevora.networking.nftables.tables."nixdots-egress".content;
    zephyrusEgressDnsGuardDisabled = zephyrus.nixDots.firewall.egressDnsGuard.enable == false;
    nmVpnDotMatchesWireguard = lib.hasInfix "type:wireguard" aevora.networking.networkmanager.settings."connection-vpn-dot"."match-device";
    sshDeniedFromGuests =
      lib.hasInfix "iifname \"virbr*\" tcp dport" aevora.networking.firewall.extraInputRules
      && lib.hasInfix "iifname \"podman*\" tcp dport" aevora.networking.firewall.extraInputRules
      && lib.hasInfix "iifname \"wgpia*\" tcp dport" aevora.networking.firewall.extraInputRules
      && lib.hasInfix "iifname \"tun*\" tcp dport" aevora.networking.firewall.extraInputRules;
    rpfilterLogBounded =
      aevora.networking.firewall.logReversePathDrops
      == false
      && lib.hasInfix "limit rate" aevora.networking.firewall.extraReversePathFilterRules;
    sshSetsBounded = lib.hasInfix "size 65535" aevora.networking.nftables.tables."nixos-fw".content;
    egressDnsGuardCoversForward = lib.hasInfix "hook forward" aevora.networking.nftables.tables."nixdots-egress".content;
    interBridgeIsolated =
      lib.hasInfix "iifname \"virbr0\" oifname \"podman*\" drop" aevora.networking.firewall.extraForwardRules
      && lib.hasInfix "iifname \"virbr0\" oifname \"virbr*\" oifname != \"virbr0\" drop" aevora.networking.firewall.extraForwardRules
      && lib.hasInfix "iifname \"virbr*\" iifname != \"virbr0\" oifname \"virbr0\" drop" aevora.networking.firewall.extraForwardRules
      && lib.hasInfix "iifname \"podman*\" oifname \"virbr*\" drop" aevora.networking.firewall.extraForwardRules;
    podmanBridgeForwarded = lib.hasInfix "iifname \"podman*\" accept" aevora.networking.firewall.extraForwardRules;
    piaEnabledOnBothHosts = aevora.nixDots.vpn.pia.enable && zephyrus.nixDots.vpn.pia.enable;
    piaAutoConnectOnBothHosts =
      aevora.nixDots.vpn.pia.autoConnect.enable
      && zephyrus.nixDots.vpn.pia.autoConnect.enable
      && aevora.nixDots.vpn.pia.autoConnect.region == "singapore"
      && aevora.nixDots.vpn.pia.autoConnect.protocol == "wireguard"
      && (aevora.systemd.user.services ? pia-autoconnect)
      && (zephyrus.systemd.user.services ? pia-autoconnect)
      && aevora.systemd.user.services.pia-autoconnect.unitConfig.ConditionUser == "ahsan"
      && builtins.elem "graphical-session.target" aevora.systemd.user.services.pia-autoconnect.wantedBy
      && lib.hasSuffix "/bin/pia-connect singapore wireguard" aevora.systemd.user.services.pia-autoconnect.serviceConfig.ExecStart;
    piaWireGuardIsDefault = aevora.nixDots.vpn.pia.defaultProtocol == "wireguard" && aevora.nixDots.vpn.pia.defaultRegion == "singapore";
    piaRegionsComplete = builtins.attrNames aevora.nixDots.vpn.pia.regions == ["hongkong" "india" "japan" "singapore"];
    piaKillSwitchOffByDefault = !(aevora.networking.nftables.tables ? "nixdots-vpn-killswitch");
    piaCredentialsOutsideStore = !(lib.hasPrefix "/nix/store" aevora.nixDots.vpn.pia.credentialsFile);
    piaOpenvpnPluginPresent = lib.any (p: lib.hasPrefix "NetworkManager-openvpn" (p.name or "")) aevora.networking.networkmanager.plugins;
    piaRefreshSandboxed =
      aevora.systemd.services."pia-refresh@".serviceConfig.ProtectSystem
      == "strict"
      && aevora.systemd.services."pia-refresh@".serviceConfig.NoNewPrivileges == true
      && aevora.systemd.services."pia-refresh@".serviceConfig.PrivateTmp == true;
    piaPolkitScoped = lib.hasInfix "pia-refresh@" aevora.security.polkit.extraConfig;
    piaAppletOnAevora = aevoraHm.services.network-manager-applet.enable == true;
    piaEnvPersistedOnAevora = lib.any (d: (d.directory or d) == "/etc/nixdots") aevora.preservation.preserveAt."/persist".directories;
    piaEnvPersistedOnZephyrus = lib.any (d: (d.directory or d) == "/etc/nixdots") zephyrus.preservation.preserveAt."/persist".directories;
    noDeadCudaCache =
      !(builtins.elem "https://cuda-maintainers.cachix.org" aevoraSubs)
      && !(builtins.elem "https://cuda-maintainers.cachix.org" zephyrusSubs);
    noDeadCudaKey =
      !(lib.any (lib.hasPrefix "cuda-maintainers.cachix.org-1:") aevoraKeys)
      && !(lib.any (lib.hasPrefix "cuda-maintainers.cachix.org-1:") zephyrusKeys);
    cacheNixosPrioritized =
      builtins.elem "https://cache.nixos.org?priority=35" aevoraSubs
      && builtins.elem "https://cache.nixos.org?priority=35" zephyrusSubs;
    noDuplicateDeterminateCache =
      !(builtins.elem "https://install.determinate.systems" aevoraSubs)
      && !(builtins.elem "https://install.determinate.systems" zephyrusSubs);
    nixNetworkResilience =
      aevora.nix.settings.connect-timeout
      == 5
      && aevora.nix.settings.stalled-download-timeout == 60
      && aevora.nix.settings.filetransfer-retry-attempts == 3
      && aevora.nix.settings.fallback == true
      && zephyrus.nix.settings.connect-timeout == 5
      && zephyrus.nix.settings.stalled-download-timeout == 60
      && zephyrus.nix.settings.filetransfer-retry-attempts == 3
      && zephyrus.nix.settings.fallback == true;
    lantianCachePresent =
      builtins.elem "https://cache.lantian.pub/lantian?priority=60" aevoraSubs
      && builtins.elem "https://cache.lantian.pub/lantian?priority=60" zephyrusSubs;
    substitutersDeduplicated =
      builtins.length aevoraSubs
      == builtins.length (lib.unique aevoraSubs)
      && builtins.length zephyrusSubs == builtins.length (lib.unique zephyrusSubs);
    trustedKeysDeduplicated =
      builtins.length aevoraKeys
      == builtins.length (lib.unique aevoraKeys)
      && builtins.length zephyrusKeys == builtins.length (lib.unique zephyrusKeys);
    trustedUsersDeduplicated =
      builtins.length aevora.nix.settings.trusted-users
      == builtins.length (lib.unique aevora.nix.settings.trusted-users)
      && builtins.length zephyrus.nix.settings.trusted-users
      == builtins.length (lib.unique zephyrus.nix.settings.trusted-users);
    substituterKeyParity =
      builtins.length aevoraSubs
      == builtins.length aevoraKeys
      && builtins.length zephyrusSubs == builtins.length zephyrusKeys;
    cacheServerDisabledByDefault = aevora.nixDots.nixCacheServer.enable == false;
    cacheServerVariantClean = failedOf cacheServerCfg == [];
    cacheServerEnablesHarmonia = cacheServerCfg.services.harmonia.cache.enable == true;
    cacheServerAddsBuilderUser = builtins.elem "nix-builder" cacheServerCfg.nix.settings.trusted-users;
    nixDotsRegistryWired =
      aevora.nix.registry.nix-dots.to
      == {
        type = "git";
        url = "file:///home/ahsan/nix-dots";
      }
      && zephyrus.nix.registry.nix-dots.to
      == {
        type = "git";
        url = "file:///home/ahsan/nix-dots";
      };
    etcNixosFlakeLinked =
      builtins.elem "L+ /etc/nixos/flake.nix - - - - /home/ahsan/nix-dots/flake.nix" aevora.systemd.tmpfiles.rules
      && builtins.elem "L+ /etc/nixos/flake.nix - - - - /home/ahsan/nix-dots/flake.nix" zephyrus.systemd.tmpfiles.rules;
    gitSafeDirectoryConfigured =
      aevora.programs.git.enable
      && zephyrus.programs.git.enable
      && lib.hasInfix "/home/ahsan/Git/configs/nix-dots" aevora.environment.etc.gitconfig.text
      && lib.hasInfix "/home/ahsan/nix-dots" zephyrus.environment.etc.gitconfig.text;
    zshExtendedGlobDisabled =
      !(builtins.elem "EXTENDED_GLOB" aevoraHm.programs.zsh.setOptions)
      && !(builtins.elem "EXTENDED_GLOB" zephyrusHm.programs.zsh.setOptions);
    usbValidTargetClean = failedOf usbValidCfg == [];
    usbValidDisablesEfiVars = usbValidCfg.boot.loader.efi.canTouchEfiVariables == false;
    usbInvalidTargetRejected = failedOf usbInvalidCfg != [];
    stylixPapirusRecolored =
      aevora.stylix.icons.enable
      && zephyrus.stylix.icons.enable
      && aevora.stylix.icons.dark == "Papirus-Dark"
      && zephyrus.stylix.icons.dark == "Papirus-Dark"
      && lib.hasPrefix "papirus-icon-theme-stylix-" aevora.stylix.icons.package.name
      && lib.hasPrefix "papirus-icon-theme-stylix-" zephyrus.stylix.icons.package.name
      && aevoraHm.stylix.icons.package.outPath == aevora.stylix.icons.package.outPath
      && zephyrusHm.stylix.icons.package.outPath == zephyrus.stylix.icons.package.outPath
      && !(lib.any (p: (p.outPath or "") == aevoraPkgs.papirus-icon-theme.outPath) aevora.environment.systemPackages)
      && !(lib.any (p: (p.outPath or "") == zephyrusPkgs.papirus-icon-theme.outPath) zephyrus.environment.systemPackages)
      && !(lib.any (p: (p.outPath or "") == aevoraPkgs.papirus-icon-theme.outPath) aevoraHm.home.packages)
      && !(lib.any (p: (p.outPath or "") == zephyrusPkgs.papirus-icon-theme.outPath) zephyrusHm.home.packages);
    noctaliaBarPluginsAndFonts = let
      expectedPlugins = [
        "noctalia/bongocat"
        "noctalia/notes"
        "noctalia/screen_recorder"
        "noctalia/timer"
        "noctalia/bitwarden"
        "nixdots/keybinds"
        "nicomaure/agy"
        "yuuto/calculator"
        "davinci13/containers"
        "umedbazarov/crashes"
        "thaer99ob/default-apps"
        "yocraft/desktop-launcher"
        "gustav0ar/drive-health"
        "apex077/eyecare"
        "nightwatch75/file-search"
        "tphilippot/git_companion"
        "anddevel/home-drawer"
        "amancode22/global-menu"
        "avivbintangaringga/nix-monitor"
        "knyrps/nix-search"
        "andrewdems/printers"
        "snowballons/todoist-manager"
        "rylos/syncthing"
        "tmelik/system-monitor"
        "davemhammer/tailscale"
        "turja-roy/todoist"
        "nightwatch75/topgrade-wrapper"
        "andrewdems/vpn-manager"
        "3dprogramin/vscode"
        "yocraft/web-launcher"
        "notfinaldev/web-search"
      ];
      checkHost = cfg: hm: let
        ns = hm.programs.noctalia.settings;
      in
        ns.bar.default.position
        == "top"
        && ns.dock.position == "bottom"
        && ns.dock.launcher_position == "start"
        && ns.widget.workspaces.label_source == "name"
        && ns.widget.workspaces.max_label_chars == 1
        && ns.widget.workspaces.hide_when_empty == false
        && ns.plugins.auto_update == "none"
        && builtins.all (src: (src.kind or "") == "path") ns.plugins.source
        && ns.plugins.enabled == expectedPlugins
        && !(builtins.elem "ayagmar/headroom" ns.plugins.enabled)
        && !(builtins.elem "rxtsel/portctl" ns.plugins.enabled)
        && ns.shell.launcher.providers."yocraft/web-launcher:web-launcher".prefix == "links"
        && ns.shell.launcher.providers."notfinaldev/web-search:search".prefix == "web"
        && hm.gtk.font.size == 10.5
        && (hm.dconf.settings."org/gnome/desktop/interface".font-name or "")
        == "${hm.stylix.fonts.sansSerif.name} 10.5"
        && cfg.stylix.fonts.sizes.applications == 11;
    in
      checkHost aevora aevoraHm && checkHost zephyrus zephyrusHm;
    lucioleFloatingSlimAndBinds = let
      checkHost = cfg: hm: let
        luciolePkg = hm.programs.luciole.package;
        portalMatch = builtins.filter (p: (p.outPath or "") == luciolePkg.outPath) cfg.xdg.portal.extraPortals;
        rules = hm.wayland.windowManager.hyprland.settings.window_rule;
        findRule = name: builtins.head (builtins.filter (r: (r.name or "") == name) rules);
        floatingRule = findRule "luciole_floating";
        chooserRule = findRule "luciole_chooser";
        hyprswhkdrc = builtins.unsafeDiscardStringContext hm.xdg.configFile."hyprswhkd/hyprswhkdrc".text;
      in
        hm.programs.luciole.enable
        && (hm.programs.luciole.settings.browser.use_ssd or false) == true
        && builtins.length portalMatch == 1
        && floatingRule.match.class == "^(dev\\.noctalia\\.luciole)$"
        && floatingRule.float == true
        && floatingRule.center == true
        && floatingRule.size == "600 min(800,(monitor_h-80))"
        && chooserRule.match.class == "^(dev\\.noctalia\\.luciole-chooser)$"
        && chooserRule.float == true
        && chooserRule.center == true
        && chooserRule.size == "600 min(800,(monitor_h-80))"
        && lib.hasInfix "luciole" hyprswhkdrc
        && !(lib.hasInfix "nautilus" (lib.toLower hyprswhkdrc));
    in
      checkHost aevora aevoraHm && checkHost zephyrus zephyrusHm;
    browserPopupsAndFilePickersCentered = let
      checkHost = hm: let
        rules = hm.wayland.windowManager.hyprland.settings.window_rule;
        findRule = name: builtins.head (builtins.filter (r: (r.name or "") == name) rules);
        signinRule = findRule "browser_signin_popup";
        chooserRule = findRule "luciole_chooser";
        portalGtkRule = findRule "xdg_desktop_portal_gtk";
        hyprLua = builtins.unsafeDiscardStringContext hm.xdg.configFile."hypr/hyprland.lua".text;
      in
        signinRule.float
        == true
        && signinRule.center == true
        && signinRule.size == "550 min(720,(monitor_h-80))"
        && lib.hasInfix "brave" signinRule.match.initial_class
        && lib.hasInfix "zen" signinRule.match.initial_class
        && lib.hasInfix "schizofox" signinRule.match.initial_class
        && chooserRule.float == true
        && chooserRule.center == true
        && portalGtkRule.float == true
        && portalGtkRule.center == true
        && portalGtkRule.size == "800 min(600,(monitor_h-80))"
        && builtins.length (lib.splitString "browser_popup_center" hyprLua) > 1
        && builtins.length (lib.splitString "is_pip_or_pinned" hyprLua) > 1;
    in
      checkHost aevoraHm && checkHost zephyrusHm;
    browserBlurWired = let
      checkHost = hm: let
        zenProfile = hm.programs.zen-browser.profiles.default;
        rules = hm.wayland.windowManager.hyprland.settings.window_rule;
        findRule = name: builtins.head (builtins.filter (r: (r.name or "") == name) rules);
        blurRule = findRule "browser_blur_opacity";
        videoRule = findRule "browser_video_opaque";
      in
        (zenProfile.settings."zen.widget.linux.transparency" or false)
        == true
        && (zenProfile.settings."widget.transparent-windows" or false) == true
        && (zenProfile.settings."browser.tabs.allow_transparent_browser" or true) == false
        && lib.hasInfix "--zen-main-browser-background-toolbar: rgba(" zenProfile.userChrome
        && blurRule.opacity == "0.93 0.88 1.0"
        && lib.hasInfix "brave" blurRule.match.class
        && lib.hasInfix "schizofox" blurRule.match.class
        && !(lib.hasInfix "zen" blurRule.match.class)
        && videoRule.opaque == true
        && lib.hasInfix "YouTube" videoRule.match.title;
    in
      checkHost aevoraHm && checkHost zephyrusHm;
    hyprlandUpstreamGitFlake =
      (hyprlandOrig.owner or "")
      == "hyprwm"
      && (hyprlandOrig.repo or "") == "Hyprland"
      && !(hyprlandOrig ? ref)
      && lib.hasInfix "+date=" upstreamHyprland.version
      && builtins.elem "https://hyprland.cachix.org" aevoraSubs
      && builtins.elem "https://hyprland.cachix.org" zephyrusSubs
      && builtins.elem "hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc=" aevoraKeys
      && builtins.elem "hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc=" zephyrusKeys
      && aevora.programs.hyprland.package.outPath == upstreamHyprland.outPath
      && zephyrus.programs.hyprland.package.outPath == upstreamHyprland.outPath
      && aevora.programs.hyprland.package.outPath != pkgs.hyprland.outPath
      && aevora.programs.hyprland.portalPackage.outPath == upstreamXdph.outPath
      && zephyrus.programs.hyprland.portalPackage.outPath == upstreamXdph.outPath
      && aevora.programs.hyprland.portalPackage.outPath != pkgs.xdg-desktop-portal-hyprland.outPath
      && aevoraHm.wayland.windowManager.hyprland.package == null
      && aevoraHm.wayland.windowManager.hyprland.portalPackage == null
      && zephyrusHm.wayland.windowManager.hyprland.package == null
      && zephyrusHm.wayland.windowManager.hyprland.portalPackage == null
      && !(lib.any (p: (p.outPath or "") == pkgs.hyprland.outPath || (p.outPath or "") == pkgs.xdg-desktop-portal-hyprland.outPath || (p.outPath or "") == pkgs.hyprcursor.outPath) aevora.environment.systemPackages)
      && !(lib.any (p: (p.outPath or "") == pkgs.hyprland.outPath || (p.outPath or "") == pkgs.xdg-desktop-portal-hyprland.outPath || (p.outPath or "") == pkgs.hyprcursor.outPath) zephyrus.environment.systemPackages)
      && !(lib.any (p: (p.outPath or "") == pkgs.hyprland.outPath || (p.outPath or "") == pkgs.xdg-desktop-portal-hyprland.outPath || (p.outPath or "") == pkgs.hyprcursor.outPath) aevoraHm.home.packages)
      && !(lib.any (p: (p.outPath or "") == pkgs.hyprland.outPath || (p.outPath or "") == pkgs.xdg-desktop-portal-hyprland.outPath || (p.outPath or "") == pkgs.hyprcursor.outPath) zephyrusHm.home.packages)
      && builtins.any (p: (p.outPath or "") == (lib.getDev upstreamHyprcursor).outPath) aevora.stylix.cursor.package.nativeBuildInputs
      && builtins.any (p: (p.outPath or "") == (lib.getDev upstreamHyprcursor).outPath) zephyrus.stylix.cursor.package.nativeBuildInputs
      && lib.all (plugin: builtins.any (dep: (dep.outPath or "") == (lib.getDev upstreamHyprland).outPath) (plugin.buildInputs or [])) aevoraHm.wayland.windowManager.hyprland.plugins
      && lib.all (plugin: builtins.any (dep: (dep.outPath or "") == (lib.getDev upstreamHyprland).outPath) (plugin.buildInputs or [])) zephyrusHm.wayland.windowManager.hyprland.plugins
      && (
        let
          pluginHyprswhkd = builtins.head (builtins.filter (p: (p.pname or "") == "hyprswhkd") aevoraHm.wayland.windowManager.hyprland.plugins);
          pkgHyprswhkd = builtins.head (builtins.filter (p: (p.pname or "") == "hyprswhkd") aevoraHm.home.packages);
        in
          pluginHyprswhkd.outPath == pkgHyprswhkd.outPath
          && !(
            pkgs.libxkbcommon.dev.outPath != hyprlandPkgs.libxkbcommon.dev.outPath
            && builtins.any (dep: (dep.outPath or "") == pkgs.libxkbcommon.dev.outPath) (pluginHyprswhkd.buildInputs or [])
          )
      );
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
