# Synthetic non-VM verification variants derived directly from the real host modules.
{
  inputs,
  self,
  pkgs,
}: let
  inherit (inputs.nixpkgs) lib;
  hostLib = import ./mkHost.nix {inherit inputs self;};

  stubAgeSecret = name:
    pkgs.writeText "stub-${name}.age" ''
      age-encryption.org/v1
      -> ssh-ed25519 stub
      stub-payload-${name}
      --- stub
    '';

  allSecretNames = [
    "ahsan-password"
    "ssh-key-configs"
    "ssh-key-personal"
    "ssh-key-work"
    "ssh-key-common"
    "ssh-key-halcyon"
    "gemini-api-key"
    "nix-access-tokens"
    "atuin-key"
    "antigravity-oauth-token"
    "antigravity-adc"
    "antigravity-plugin-secrets"
    "consensus-api-key"
    "pia-credentials"
  ];
  mkPhase2Agenix = {
    hostName,
    baseModules,
  }:
    hostLib.mkHost {
      inherit hostName;
      extraModules =
        baseModules
        ++ [
          {
            nixDots.secrets = {
              enable = true;
              usePersistHostKey = true;
              geminiApiKey.enable = true;
              nixAccessTokens.enable = true;
              atuinKey.enable = true;
              antigravityOauth.enable = true;
              antigravityAdc.enable = true;
              antigravityPluginSecrets.enable = true;
              consensusApiKey.enable = true;
              piaCredentials.enable = true;
            };
            age.secrets = builtins.listToAttrs (map (name: {
                inherit name;
                value.file = lib.mkForce (stubAgeSecret name);
              })
              allSecretNames);
          }
        ];
    };
in {
  # Phase-2 agenix full-stack variants using pure store-path stub `.age` files.
  aevoraPhase2Agenix = mkPhase2Agenix {
    hostName = "aevora";
    baseModules = hostLib.aevoraModules;
  };

  zephyrusPhase2Agenix = mkPhase2Agenix {
    hostName = "zephyrus";
    baseModules = hostLib.zephyrusModules;
  };

  # Opt-in post-install Harmonia + remote-builder variant of `aevora`.
  aevoraCacheServer = hostLib.mkHost {
    hostName = "aevora";
    extraModules =
      hostLib.aevoraModules
      ++ [
        {
          nixDots.nixCacheServer = {
            enable = true;
            bindAddress = "127.0.0.1";
            port = 5000;
            remoteBuilder = {
              enable = true;
              authorizedKeys = [
                "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMockBuilderKeyForEvalVerificationOnly nix-builder@zephyrus"
              ];
            };
          };
        }
      ];
  };

  # Synthetic USB-rehearsal target with a valid `/dev/disk/by-id/usb-*` device path for eval tests.
  aevoraUsbSynthetic = hostLib.mkAevoraUsb {
    usbDevice = "/dev/disk/by-id/usb-Samsung_PSSD_T7_Shield_SYNTHETIC-0:0";
  };

  # Negative safety test: USB rehearsal target pointing at an internal NVMe must fail assertions.
  aevoraUsbInvalidTarget = hostLib.mkAevoraUsb {
    usbDevice = "/dev/disk/by-id/nvme-Corsair_MP400_20428274000129552382_1";
  };
}
