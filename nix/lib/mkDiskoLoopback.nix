# Pure entrypoint used by `nix run .#lab-disko-loopback` to build aevora's real Disko
# scripts (`diskoScript`, `formatScript`, `mountScript`, `etc`) targeting temporary loop devices.
{
  flake ? builtins.getFlake (toString ../..),
  primary,
  secondary,
  passwordFile,
  rootMountPoint ? "/mnt",
  swapSize ? "1G",
  espSize ? "512M",
}: let
  system = "x86_64-linux";
  pkgs = import flake.inputs.nixpkgs {
    inherit system;
    config.allowUnfree = true;
  };
  variants = import ./variants.nix {
    inherit (flake) inputs;
    self = flake;
    inherit pkgs;
  };
  loopSys = variants.mkDiskoLoopback {
    primaryDevice = primary;
    secondaryDevice = secondary;
    inherit passwordFile rootMountPoint swapSize espSize;
  };
in {
  inherit (loopSys.config.system.build) diskoScript diskoScriptNoDeps formatScript mountScript mountScriptNoDeps etc;
}
