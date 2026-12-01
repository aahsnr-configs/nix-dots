{pkgs, ...}: {
  services.clamav = {
    package = pkgs.clamav;
    scanner = {
      enable = true;
      scanDirectories = ["/home" "/var/lib" "/tmp" "/etc" "/var/tmp"];
      interval = "*-*-* 04:00:00";
    };
    updater = {
      enable = true;
      interval = "hourly";
      frequency = 12;
    };
    fangfrisch.enable = false;
    daemon.enable = true;
  };
}
