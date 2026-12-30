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
      name = "browser_blur_opacity";
      match.class = "(?i)^(brave(-browser|-origin)?|com\\.brave\\.(browser|origin)|firefox|org\\.mozilla\\.firefox|navigator|schizofox)$";
      opacity = "0.93 0.88 1.0";
    }
    {
      name = "browser_video_opaque";
      match = {
        class = "(?i)^(brave(-browser|-origin)?|com\\.brave\\.(browser|origin)|firefox|org\\.mozilla\\.firefox|navigator|schizofox)$";
        title = "(?i)^.*(YouTube|Twitch|Netflix|Vimeo|Crunchyroll|Prime Video|Disney\\+|Jellyfin|Plex).*$";
      };
      opacity = "1.0 override 1.0 override 1.0 override";
      opaque = true;
    }
    {
      name = "browser_signin_popup";
      match = {
        initial_class = "(?i)^(brave(-browser|-origin)?|com\\.brave\\.(browser|origin)|zen(-(beta|alpha|twilight|browser))?|app\\.zen_browser\\.zen|firefox|org\\.mozilla\\.firefox|navigator|schizofox)$";
        initial_title = "(?i)^((Untitled|about:blank|Sign in - Google Accounts) - Brave( Origin)?|.*(\\b(Sign[ -]?In|Log[ -]?In)\\b|Google Accounts|accounts\\.google\\.com|login\\.microsoftonline\\.com|login\\.live\\.com|appleid\\.apple\\.com|Choose an account|Pick an account|Continue with (Google|Apple|GitHub|Microsoft)|OAuth|Authorize|Single Sign-On|\\bSSO\\b|Auth0|Okta|Authenticate|2-Step Verification|Two-Factor|Verify it's you|Passkey).*)$";
      };
      float = true;
      center = true;
      size = "550 min(720,(monitor_h-80))";
    }
    {
      name = "luciole_floating";
      match.class = "^(dev\\.noctalia\\.luciole)$";
      float = true;
      center = true;
      size = "600 min(800,(monitor_h-80))";
    }
    {
      name = "luciole_chooser";
      match.class = "^(dev\\.noctalia\\.luciole-chooser)$";
      float = true;
      center = true;
      size = "600 min(800,(monitor_h-80))";
    }
    {
      name = "xdg_desktop_portal_gtk";
      match.class = "(?i)^(xdg-desktop-portal-gtk|org\\.freedesktop\\.impl\\.portal\\.desktop\\.(gtk|gnome|kde)|hyprland-file-picker|zenity|org\\.gnome\\.zenity|kdialog)$";
      float = true;
      center = true;
      size = "800 min(600,(monitor_h-80))";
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
      match.title = "(?i)^(Select|Open|Choose|Upload)( a)? (File|Folder|Image)(s)?(\\b.*)?$";
      float = true;
      center = true;
    }
    {
      name = "dialog_file_ops";
      match.title = "(?i)^File (Operation|Upload)( Progress)?(\\b.*)?$";
      float = true;
      center = true;
    }
    {
      name = "dialog_properties";
      match.title = "^.+ Properties$";
      float = true;
      center = true;
    }
    {
      name = "dialog_export_png";
      match.title = "^Export Image as PNG$";
      float = true;
      center = true;
    }
    {
      name = "dialog_save_as";
      match.title = "(?i)^(Save (As|File|Image)|Enter name of file to save to)(\\b.*)?$";
      float = true;
      center = true;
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

    # Enforce monitor-centered floating for OAuth / Sign-In popups (Brave, Brave Origin, Zen, Schizofox)
    # and website file-picker portals so Wayland parent-relative positioning (`WindowTarget.cpp`) never
    # places them at the center of the browser window instead of the monitor center.
    # Also resizes late-floated browser popups to popup geometry, excludes Picture-in-Picture / pinned
    # windows, unfloats regular Brave windows that briefly mapped as "Untitled - Brave", and expires
    # the title watcher after 5 s so normal browser windows never float on later navigation.
    browser_popup_center._var = inline ''
      (function()
        local browser_classes = {
          ["brave-browser"] = true,
          ["brave-origin"] = true,
          ["brave"] = true,
          ["com.brave.browser"] = true,
          ["com.brave.origin"] = true,
          ["zen"] = true,
          ["zen-beta"] = true,
          ["zen-alpha"] = true,
          ["zen-twilight"] = true,
          ["zen-browser"] = true,
          ["app.zen_browser.zen"] = true,
          ["firefox"] = true,
          ["org.mozilla.firefox"] = true,
          ["navigator"] = true,
          ["schizofox"] = true,
        }
        local brave_classes = {
          ["brave-browser"] = true,
          ["brave-origin"] = true,
          ["brave"] = true,
          ["com.brave.browser"] = true,
          ["com.brave.origin"] = true,
        }
        local picker_classes = {
          ["dev.noctalia.luciole-chooser"] = true,
          ["xdg-desktop-portal-gtk"] = true,
          ["org.freedesktop.impl.portal.desktop.gtk"] = true,
          ["org.freedesktop.impl.portal.desktop.gnome"] = true,
          ["org.freedesktop.impl.portal.desktop.kde"] = true,
          ["hyprland-file-picker"] = true,
          ["zenity"] = true,
          ["org.gnome.zenity"] = true,
          ["kdialog"] = true,
        }

        local function is_pip_or_pinned(w, title)
          if w ~= nil and w.pinned == true then return true end
          local lower = (title or ""):lower()
          return lower == "picture-in-picture"
        end

        local function is_signin_title(t)
          local lower = (t or ""):lower()
          if lower == "" then return false end
          local padded = " " .. lower .. " "
          return lower:find("sign in", 1, true) ~= nil
            or lower:find("sign-in", 1, true) ~= nil
            or padded:match("[^%w]signin[^%w]") ~= nil
            or lower:find("log in", 1, true) ~= nil
            or lower:find("log-in", 1, true) ~= nil
            or padded:match("[^%w]login[^%w]") ~= nil
            or lower:find("google accounts", 1, true) ~= nil
            or lower:find("accounts.google.com", 1, true) ~= nil
            or lower:find("login.microsoftonline.com", 1, true) ~= nil
            or lower:find("login.live.com", 1, true) ~= nil
            or lower:find("appleid.apple.com", 1, true) ~= nil
            or lower:find("choose an account", 1, true) ~= nil
            or lower:find("pick an account", 1, true) ~= nil
            or lower:find("continue with google", 1, true) ~= nil
            or lower:find("continue with apple", 1, true) ~= nil
            or lower:find("continue with github", 1, true) ~= nil
            or lower:find("continue with microsoft", 1, true) ~= nil
            or lower:find("oauth", 1, true) ~= nil
            or lower:find("authorize", 1, true) ~= nil
            or lower:find("single sign-on", 1, true) ~= nil
            or padded:match("[^%w]sso[^%w]") ~= nil
            or lower:find("auth0", 1, true) ~= nil
            or lower:find("okta", 1, true) ~= nil
            or lower:find("authenticate", 1, true) ~= nil
            or lower:find("authentication", 1, true) ~= nil
            or lower:find("2-step verification", 1, true) ~= nil
            or lower:find("two-factor", 1, true) ~= nil
            or lower:find("verify it's you", 1, true) ~= nil
            or lower:find("passkey", 1, true) ~= nil
        end

        local function is_file_dialog_title(t)
          local lower = (t or ""):lower()
          return lower:match("^file upload") ~= nil
            or lower:match("^upload file") ~= nil
            or lower:match("^open file") ~= nil
            or lower:match("^open folder") ~= nil
            or lower:match("^open image") ~= nil
            or lower:match("^select file") ~= nil
            or lower:match("^select a file") ~= nil
            or lower:match("^select folder") ~= nil
            or lower:match("^select a folder") ~= nil
            or lower:match("^choose file") ~= nil
            or lower:match("^choose a file") ~= nil
            or lower:match("^choose folder") ~= nil
            or lower:match("^choose a folder") ~= nil
            or lower:match("^save as") ~= nil
            or lower:match("^save file") ~= nil
            or lower:match("^save image") ~= nil
            or lower:match("^enter name of file to save to") ~= nil
        end

        local function is_transient_title(t)
          if is_signin_title(t) or is_file_dialog_title(t) then return false end
          return t == ""
            or t == "Untitled - Brave"
            or t == "Untitled - Brave Origin"
            or t == "about:blank"
            or t == "about:blank - Brave"
            or t == "about:blank - Brave Origin"
            or t == "Mozilla Firefox"
            or t == "Zen Browser"
            or t == "Schizofox"
            or t == "Connecting..."
            or t == "Loading..."
            or t:match("^https://") ~= nil
            or t:match("^http://") ~= nil
        end

        local function find_window(addr)
          if addr == nil or hl.get_windows == nil then return nil end
          local ok, wins = pcall(hl.get_windows)
          if not ok or type(wins) ~= "table" then return nil end
          for i = 1, #wins do
            local win = wins[i]
            if win ~= nil and win.address == addr then
              return win
            end
          end
          return nil
        end

        local function popup_height_for(w)
          local mh = 1080
          if w ~= nil then
            local ok_mon, mon = pcall(function() return w.monitor end)
            if ok_mon and mon ~= nil then
              local ok_mode, mode = pcall(function() return mon.mode end)
              if ok_mode and type(mode) == "table" and (mode.height or 0) > 0 then
                mh = mode.height
              else
                local scale = tonumber(mon.scale) or 1.0
                if scale <= 0 then scale = 1.0 end
                if (mon.height or 0) > 0 then
                  mh = mon.height / scale
                end
              end
            end
          end
          return math.max(400, math.min(720, math.floor(mh - 80)))
        end

        local function center_on_monitor(addr)
          if addr == nil then return end
          local sel = "address:" .. tostring(addr)
          pcall(function()
            hl.dispatch(hl.dsp.window.center({ window = sel }))
          end)
          if hl.timer ~= nil then
            for _, delay in ipairs({ 30, 120 }) do
              hl.timer(function()
                local live = find_window(addr)
                if live ~= nil and live.floating and not is_pip_or_pinned(live, live.title) then
                  pcall(function()
                    hl.dispatch(hl.dsp.window.center({ window = sel }))
                  end)
                end
              end, { timeout = delay, type = "oneshot" })
            end
          end
        end

        local function float_resize_and_center(w)
          if w == nil or w.address == nil then return end
          local sel = "address:" .. tostring(w.address)
          if not w.floating then
            pcall(function()
              hl.dispatch(hl.dsp.window.float({ action = "set", window = sel }))
            end)
          end
          pcall(function()
            hl.dispatch(hl.dsp.window.resize({
              x = 550,
              y = popup_height_for(w),
              relative = false,
              window = sel,
            }))
          end)
          center_on_monitor(w.address)
        end

        hl.on("window.open", function(w)
          if w == nil or w.address == nil then return end
          local cls = (w.class or w.initial_class or ""):lower()
          local init_title = w.initial_title or ""
          local cur_title = w.title or ""

          if is_pip_or_pinned(w, init_title) or is_pip_or_pinned(w, cur_title) then
            return
          end

          -- Always monitor-center website file pickers / upload dialogs regardless of parent window position.
          if picker_classes[cls] or is_file_dialog_title(init_title) or is_file_dialog_title(cur_title) then
            if not w.floating then
              pcall(function()
                hl.dispatch(hl.dsp.window.float({ action = "set", window = "address:" .. tostring(w.address) }))
              end)
            end
            center_on_monitor(w.address)
            return
          end

          if not browser_classes[cls] then return end

          local is_brave_untitled =
            brave_classes[cls] == true
            and (
              init_title == "Untitled - Brave"
              or init_title == "Untitled - Brave Origin"
              or init_title == "about:blank - Brave"
              or init_title == "about:blank - Brave Origin"
            )

          if is_signin_title(init_title) or is_signin_title(cur_title) then
            float_resize_and_center(w)
            return
          elseif is_brave_untitled then
            if not w.floating then
              pcall(function()
                hl.dispatch(hl.dsp.window.float({ action = "set", window = "address:" .. tostring(w.address) }))
              end)
            end
            center_on_monitor(w.address)
          elseif w.floating then
            -- Already-floating browser child/modal popup (excluding PiP/pinned handled above).
            center_on_monitor(w.address)
            return
          end

          local target = w.address
          local cleaned = false
          local title_sub, close_sub
          local function cleanup()
            if cleaned then return end
            cleaned = true
            if title_sub ~= nil then title_sub:remove(); title_sub = nil end
            if close_sub ~= nil then close_sub:remove(); close_sub = nil end
          end

          if hl.timer ~= nil then
            hl.timer(function()
              if cleaned then return end
              cleanup()
              if is_brave_untitled then
                local live = find_window(target)
                if live ~= nil and live.floating and not is_pip_or_pinned(live, live.title) and not is_signin_title(live.title) and not is_file_dialog_title(live.title) then
                  pcall(function()
                    hl.dispatch(hl.dsp.window.float({ action = "unset", window = "address:" .. tostring(target) }))
                  end)
                end
              end
            end, { timeout = 5000, type = "oneshot" })
          end

          title_sub = hl.on("window.title", function(tw)
            if cleaned or tw == nil or tw.address ~= target then return end
            local title = tw.title or ""
            if is_pip_or_pinned(tw, title) then
              cleanup()
              return
            end
            if is_signin_title(title) then
              cleanup()
              float_resize_and_center(tw)
              return
            end
            if is_file_dialog_title(title) then
              cleanup()
              if not tw.floating then
                pcall(function()
                  hl.dispatch(hl.dsp.window.float({ action = "set", window = "address:" .. tostring(target) }))
                end)
              end
              center_on_monitor(target)
              return
            end
            if is_transient_title(title) then return end
            cleanup()
            if is_brave_untitled then
              pcall(function()
                hl.dispatch(hl.dsp.window.float({ action = "unset", window = "address:" .. tostring(target) }))
              end)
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
