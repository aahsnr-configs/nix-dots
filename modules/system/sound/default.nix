# PipeWire audio stack replacing PulseAudio/ALSA, with WirePlumber Bluetooth headset tuning.
# Plain-English summary:
# - Provides low-latency audio, 32-bit ALSA support (for Steam/Wine games), and high-quality
#   Bluetooth audio codecs (SBC-XQ and mSBC) with hardware volume control.
{...}: {
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    audio.enable = true;
    pulse.enable = true;
    wireplumber = {
      enable = true;
      extraConfig."10-bluez" = {
        "monitor.bluez.properties" = {
          "bluez5.enable-sbc-xq" = true;
          "bluez5.enable-msbc" = true;
          "bluez5.enable-hw-volume" = true;
          "bluez5.roles" = [
            "hsp_hs"
            "hsp_ag"
            "hfp_hf"
            "hfp_ag"
          ];
        };
      };
    };
  };
}
