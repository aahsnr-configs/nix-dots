# Optional guest integration daemons (QEMU guest agent + SPICE clipboard/folder sharing).
# Off by default on bare-metal hosts; set `vm.guest-services.enable = true` when testing inside a VM.
{
  lib,
  config,
  ...
}:
with lib; let
  cfg = config.vm.guest-services;
in {
  options.vm.guest-services = {
    enable = mkEnableOption "Enable Virtual Machine Guest Services";
  };

  config = mkIf cfg.enable {
    services = {
      qemuGuest.enable = true;
      spice-vdagentd.enable = true;
      spice-webdavd.enable = true;
    };
  };
}
