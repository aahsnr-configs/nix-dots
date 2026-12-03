{...}: {
  networking = {
    networkmanager = {
      enable = true;
      #wifi.powersave = false;
    };
    firewall = {
      enable = true;
      allowPing = false;
      logReversePathDrops = true;
      checkReversePath = "loose";
    };
  };

  # slows down boot time
  systemd.services.NetworkManager-wait-online.enable = false;
}
