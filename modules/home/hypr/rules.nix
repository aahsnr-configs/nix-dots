# Hyprland window rules (floating, centering, sizing, opacity) and layer blur rules.
# Plain-English summary:
# - Rules are evaluated top-to-bottom (later matching rules override earlier ones), so
#   general rules like `center-floating` and `noctalia_floating` go BEFORE specific overrides.
{lib, ...}: let
  inherit (import ./vars.nix {inherit lib;}) inline;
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
      name = "modal_floating";
      match.modal = true;
      float = true;
      center = true;
    }
    {
      name = "kitty_no_maximize";
      match.class = "^(kitty|kitty-dropterm)$";
      fullscreen_state = "0 0";
      suppress_event = "maximize";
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
      match.class = "^Bitwarden$";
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
      name = "brave_google_signin_popup";
      match = {
        initial_class = "^(brave-browser|brave-origin)$";
        initial_title = "^(Untitled|Sign in - Google Accounts) - Brave( Origin)?$";
      };
      float = true;
      center = true;
      size = "550 720";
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
      name = "file_roller_gnome";
      match.class = "^org\\.gnome\\.FileRoller$";
      float = true;
    }
    {
      name = "file_roller_legacy";
      match.class = "^file-roller$";
      float = true;
    }
    {
      name = "imv_floating";
      match.class = "^imv$";
      float = true;
    }
    {
      name = "printer_config_floating";
      match.class = "^system-config-printer$";
      float = true;
    }
    {
      name = "audio_and_icon_browser_floating";
      match.class = "^(org\\.pulseaudio\\.pavucontrol|yad-icon-browser)$";
      float = true;
      size = "60% 70%";
      center = true;
    }
    {
      name = "dialog_select_open";
      match.title = "^(Select|Open)( a)? (File|Folder)(s)?$";
      float = true;
    }
    {
      name = "dialog_file_ops";
      match.title = "^File (Operation|Upload)( Progress)?$";
      float = true;
    }
    {
      name = "dialog_properties";
      match.title = "^.+ Properties$";
      float = true;
    }
    {
      name = "dialog_export_png";
      match.title = "^Export Image as PNG$";
      float = true;
    }
    {
      name = "dialog_save_as";
      match.title = "^Save As$";
      float = true;
    }
    {
      name = "dialog_library";
      match.title = "^Library$";
      float = true;
    }
    {
      name = "Picture-in-Picture";
      match.title = "^(Picture-in-Picture)$";
      float = true;
      move = "(monitor_w*0.68) (monitor_h*0.07)";
      opacity = "0.95 0.75";
      pin = true;
      keep_aspect_ratio = true;
      size = "(monitor_w*0.3) (monitor_h*0.3)";
    }
    {
      name = "xwayland_floating_popups";
      match = {
        xwayland = true;
        title = "^win[0-9]+$";
      };
      no_dim = true;
      no_shadow = true;
      rounding = 10;
    }
  ];
in {
  wayland.windowManager.hyprland.settings = {
    window_rule = floatingRules;

    # Brave OAuth popups spawn with initialTitle "Untitled - Brave" and start
    # floating immediately via `brave_google_signin_popup` above (no tiled flash).
    # If a regular Brave window ever briefly starts as "Untitled - Brave", wait
    # for its first resolved title and unfloat it unless it is a Google Sign-in.
    brave_signin_float._var = inline ''
      (function()
        local function is_transient_title(t)
          return t == ""
            or t == "Untitled - Brave"
            or t == "Untitled - Brave Origin"
            or t == "about:blank"
            or t == "about:blank - Brave"
            or t == "about:blank - Brave Origin"
            or t:match("^https?://") ~= nil
            or t:find("accounts.google.com", 1, true) ~= nil
        end

        hl.on("window.open", function(w)
          if w == nil or w.address == nil then return end
          if w.class ~= "brave-browser" and w.class ~= "brave-origin" then return end
          if w.initial_title ~= "Untitled - Brave" and w.initial_title ~= "Untitled - Brave Origin" then return end

          local target = w.address
          local title_sub, close_sub
          local function cleanup()
            if title_sub ~= nil then title_sub:remove(); title_sub = nil end
            if close_sub ~= nil then close_sub:remove(); close_sub = nil end
          end

          title_sub = hl.on("window.title", function(tw)
            if tw == nil or tw.address ~= target then return end
            local title = tw.title or ""
            if is_transient_title(title) then return end
            cleanup()
            if not title:match("^Sign in %- Google Accounts") then
              hl.dispatch(hl.dsp.window.float({ action = "unset", window = tw }))
            end
          end)

          close_sub = hl.on("window.close", function(cw)
            if cw ~= nil and cw.address == target then
              cleanup()
            end
          end)
        end)
      end)()
    '';

    layer_rule = [
      {
        name = "noctalia";
        match.namespace = "^noctalia-(bar-.+|notification|dock|panel|attached-panel|osd|window-switcher|plugin:.+|desktop-widget-.+)$";
        # Noctalia handles its own QML panel/popup animations; skip compositor layer animations.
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
