{...}: {
  services.logind.settings.Login = {
    HandleLidSwitch = "suspend-then-hibernate";
    HandleLidSwitchExternalPower = "hibernate";
    HandleRebootKey = "reboot";
    HandlePowerKey = "lock";
    HandlePowerKeyLongPress = "poweroff";
  };

  systemd.sleep.settings.Sleep = {
    HibernateDelaySec = 600;
    SuspendState = "mem";
  };
}
