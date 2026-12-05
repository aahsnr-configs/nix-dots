# Renders the nftables rulesets of the real firewall modules (no VM, no build) for the netns labs.
# Usage: NIXDOTS_REPO=/path/to/nix-dots nix eval --offline --no-write-lock-file --impure --json --file render-rulesets.nix
# Output: { aevora, zephyrus, aevoraKillswitch, aevoraResolved, zephyrusResolved } (strings)
let
  repo = builtins.getEnv "NIXDOTS_REPO";
  f = builtins.getFlake ("path:" + repo);
  inherit (f.inputs) nixpkgs;
  system = "x86_64-linux";
  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
  };
  modulesDir = repo + "/modules/system";
  evalHost = extra:
    (import "${nixpkgs}/nixos/lib/eval-config.nix" {
      inherit system;
      specialArgs = {
        inherit (f) inputs;
        self = f;
      };
      modules =
        [
          (modulesDir + "/network")
          (modulesDir + "/printing")
          (modulesDir + "/secrets")
          (modulesDir + "/openssh")
          (modulesDir + "/virtualization/qemu.nix")
          {
            nixpkgs.pkgs = pkgs;
            system.stateVersion = "25.11";
            boot.loader.grub.enable = false;
            fileSystems."/" = {
              device = "nodev";
              fsType = "ext4";
            };
            users.users.ahsan = {
              isNormalUser = true;
              extraGroups = ["wheel"];
            };
            # Rootful Podman bridge rules (modules/system/virtualization/podman.nix) without the
            # unrelated NVIDIA assertion that needs the full desktop module graph.
            networking.firewall.extraForwardRules = ''
              iifname "podman*" oifname "virbr*" drop comment "isolate Podman bridges from libvirt guests"
              iifname "podman*" accept comment "rootful Podman bridge egress"
            '';
          }
        ]
        ++ extra;
    }).config;
  strict = [
    {
      services.resolved.settings.Resolve.DNSOverTLS = "true";
      nixDots.firewall.egressDnsGuard.enable = true;
    }
  ];
  aevora = evalHost strict;
  zephyrus = evalHost [];
  killswitch = evalHost (strict
    ++ [
      {
        nixDots.vpn.pia.enable = true;
        nixDots.vpn.pia.killSwitch.enable = true;
      }
    ]);
  renderNft = cfg:
    pkgs.lib.concatStringsSep "\n" (
      pkgs.lib.mapAttrsToList (_: t: ''
        table ${t.family} ${t.name} {
        ${t.content}
        }
      '')
      cfg.networking.nftables.tables
    );
in {
  aevora = renderNft aevora;
  zephyrus = renderNft zephyrus;
  aevoraKillswitch = renderNft killswitch;
  aevoraResolved = aevora.environment.etc."systemd/resolved.conf".text;
  zephyrusResolved = zephyrus.environment.etc."systemd/resolved.conf".text;
}
