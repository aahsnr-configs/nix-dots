# Authoritative NixOS host definitions for this flake (`aevora` desktop and `zephyrus` laptop).
# Built via `nix/lib/mkHost.nix` so real hosts, USB rehearsal, and verification variants
# share one single source of truth with zero config duplication.
{self, ...}: let
  inherit (self) inputs;
  hostLib = import ../nix/lib/mkHost.nix {inherit inputs self;};
in {
  aevora = hostLib.mkHost {
    hostName = "aevora";
    extraModules = hostLib.aevoraModules;
  };

  zephyrus = hostLib.mkHost {
    hostName = "zephyrus";
    extraModules = hostLib.zephyrusModules;
  };
}
