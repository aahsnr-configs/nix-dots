_: let
  floatingRules = [
    {
      name = "ghostty_opacity";
      match.class = "^(com\\.mitchellh\\.ghostty)$";
      opacity = "0.95 0.95";
    }
    {
      name = "kitty_no_maximize";
      match.class = "^(kitty|kitty-dropterm)$";
      fullscreen_state = "0 0";
      suppress_event = "maximize";
    }
    {
      name = "kitty_floating";
      match.class = "^(kitty-dropterm)$";
      size = "70% 70%";
      float = true;
      animation = "slidein";
    }
    {
      name = "yazi_floating";
      match.class = "^(pypr-yazi)$";
      size = "80% 80%";
      float = true;
      animation = "slidein";
    }
    {
      name = "shelly_floating";
      match.class = "^(com\\.shellyorg\\.shelly)$";
      float = true;
      animation = "popin";
      size = "500 400";
    }
    {
      name = "noctalia_settings_floating";
      match = {
        class = "^(dev\\.noctalia\\.Noctalia)$";
        title = "^(Noctalia Settings)$";
      };
      float = true;
      center = true;
      animation = "popin";
      size = "600 600";
    }
    {
      name = "lutris floating";
      match.class = "^(net\\.lutris\\.Lutris)$";
      float = true;
      center = true;
      animation = "popin";
      size = "1000 800";
    }
    {
      name = "bitwarden_floating";
      match.class = "Bitwarden";
      float = true;
      center = true;
      animation = "popin";
      size = "800 400";
    }
    {
      name = "bleachbit_floating";
      match.class = "^(org\\.bleachbit\\.BleachBit)$";
      float = true;
      animation = "popin";
      size = "600 600";
      no_blur = true;
      no_anim = true;
    }
    {
      name = "thunar_floating";
      match.class = "^(thunar)$";
      float = true;
      animation = "popin";
      size = "800 600";
    }
    {
      name = "Thunar-Progress-bar";
      match = {
        class = "^(thunar)$";
        title = "^(File Operation Progress)$";
      };
      float = true;
      center = true;
      move = "(cursor_x-(window_w*0.05)) (cursor_y-(window_h*0.6))";
      size = "(monitor_w*0.26) (monitor_h*0.18)";
    }
    {
      name = "qt5ct_floating";
      match.class = "^(qt5ct)$";
      float = true;
      center = true;
      size = "800 600";
    }
    {
      name = "qt6ct_floating";
      match.class = "^(qt6ct)$";
      float = true;
      center = true;
      size = "800 600";
    }
    {
      name = "nwg_look";
      match.class = "^(nwg-look)$";
      float = true;
      center = true;
      size = "600 400";
    }
    {
      name = "bitwarden_popup";
      match = {
        class = "^(brave-nngceckbapebfimnlniiiahkandclblb-Default)$";
        title = "^(_crx_nngceckbapebfimnlniiiahkandclblb)$";
      };
      float = true;
      size = "450 600";
      move = "(cursor_x-(window_w*0.5)) (cursor_y-(window_h*0.5))";
      no_blur = true;
      no_anim = true;
    }
    {
      name = "google_signin_browser_popups";
      match = {
        class = "^(brave-browser|zen)$";
        initial_title = "^(Untitled - Brave|Zen Browser)$";
      };
      float = true;
      center = true;
    }
    {
      name = "xdg_desktop_portal_gtk";
      match.class = "^(xdg-desktop-portal-gtk)$";
      size = "600 600";
      float = true;
      move = "(cursor_x-(window_w*0.05)) (cursor_y-(window_h*0.6))";
      no_blur = true;
    }
    {
      name = "center-floating";
      match = {
        float = true;
        xwayland = false;
      };
      center = true;
    }
    {
      match.class = "org\\.gnome\\.FileRoller";
      float = true;
    }
    {
      match.class = "file-roller";
      float = true;
    }
    {
      match.class = "imv";
      float = true;
    }
    {
      match.class = "system-config-printer";
      float = true;
    }
    {
      match.class = "CachyOSHello";
      float = true;
    }
    {
      match.class = "org\\.pulseaudio\\.pavucontrol|yad-icon-browser";
      float = true;
      size = "60% 70%";
      center = true;
    }
    {
      match.title = "(Select|Open)( a)? (File|Folder)(s)?";
      float = true;
    }
    {
      match.title = "File (Operation|Upload)( Progress)?";
      float = true;
    }
    {
      match.title = ".* Properties";
      float = true;
    }
    {
      match.title = "Export Image as PNG";
      float = true;
    }
    {
      match.title = "GIMP Crash Debug";
      float = true;
    }
    {
      match.title = "Save As";
      float = true;
    }
    {
      match.title = "Library";
      float = true;
    }
    {
      name = "Picture-in-Picture";
      match.title = "^(Picture-in-Picture)$";
      float = true;
      move = "72% 7%";
      opacity = "0.95 0.75";
      pin = true;
      keep_aspect_ratio = true;
      size = "(monitor_w*0.3) (monitor_h*0.3)";
    }
    {
      match = {
        xwayland = true;
        title = "win[0-9]+";
      };
      no_dim = true;
      no_shadow = true;
      rounding = 10;
    }
    {
      match.class = "dev.noctalia.Noctalia";
      float = true;
      size = [1080 920];
    }
  ];
in {
  wayland.windowManager.hyprland.settings = {
    window_rule = floatingRules;

    layer_rule = [
      {
        name = "noctalia";
        match.namespace = "^noctalia-(bar-.+|notification|dock|panel|attached-panel|osd|window-switcher)$";
        no_anim = true;
        ignore_alpha = 0.5;
        blur = true;
        blur_popups = true;
      }
      {
        name = "blur_layers";
        match.namespace = "^(rofi|notifications|quickshell:.*)$";
        blur = true;
        ignore_alpha = 1;
      }
      {
        match.namespace = "gtk4-layer-shell";
        no_anim = true;
      }
    ];
  };
}
