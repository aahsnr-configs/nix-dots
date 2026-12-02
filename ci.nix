{
  lib,
  nixosConfigurations,
}:
lib.mapAttrs
(_: host: host.config.system.build.toplevel)
nixosConfigurations
