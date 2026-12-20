# Hyprland window rules (floating, centering, sizing, opacity) and layer blur rules.
# Plain-English summary:
# - Rules are evaluated top-to-bottom (later matching rules override earlier ones), so
#   general rules like `center-floating` and `noctalia_floating` go BEFORE specific overrides.
{...}: let
  floatingRules = [
    # Default-center native Wayland floating windows first; specific popups below can override position.
    {
      name = "center-floating";
      match = {
        float = true;
        xwayland = false;
      };
      center = true;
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
    # Broad Noctalia window rule comes BEFORE the more specific Noctalia Settings rule below.
    {
      name = "noctalia_floating";
      match.class = "^(dev\\.noctalia\\.Noctalia)$";
      float = true;
      size = "70% 80%";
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
      size = "600 600";
      no_blur = true;
      no_anim = true;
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
      name = "luciole_chooser";
      match.class = "^(dev\\.noctalia\\.luciole-chooser)$";
      float = true;
      center = true;
      size = "65% 70%";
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
  ];
in {
  wayland.windowManager.hyprland.settings = {
    window_rule = floatingRules;

    layer_rule = [
      {
        name = "noctalia";
        match.namespace = "^noctalia-(bar-.+|notification|dock|panel|attached-panel|osd|window-switcher|plugin:.+|desktop-widget-.+)$";
        no_anim = true;
        ignore_alpha = 0.2;
        blur = true;
        blur_popups = true;
      }
      {
        match.namespace = "gtk4-layer-shell";
        no_anim = true;
      }
    ];
  };
}
