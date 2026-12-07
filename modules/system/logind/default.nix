# Systemd-logind power button and laptop lid actions.
# Plain-English summary:
# - Short power-button press locks the screen; long press powers off.
# - Closing the laptop lid suspends to RAM, then automatically hibernates to encrypted swap after 10 min (600s).
{...}: {
  services.logind.settings.Login = {
    HandleLidSwitch = "suspend-then-hibernate";
    HandleLidSwitchExternalPower = "suspend-then-hibernate";
    HandleRebootKey = "reboot";
    HandlePowerKey = "lock";
    HandlePowerKeyLongPress = "poweroff";
  };

  systemd.sleep.settings.Sleep = {
    HibernateDelaySec = 600;
    SuspendState = "mem";
  };
}
