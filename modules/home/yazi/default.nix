# Yazi terminal file manager configuration.
# Plain-English summary:
# - Uses `yy` shell wrapper so exiting Yazi changes your terminal directory.
# - Opens images with NixPak-sandboxed `imv` and Office files with NixPak `onlyoffice-desktopeditors`.
# - Enables local plugins: archive, bunny bookmarks, bypass, chmod, full-border, git, mount, smart-enter, starship.
{
  pkgs,
  osConfig ? null,
  ...
}: {
  programs.yazi = {
    enable = true;
    shellWrapperName = "yy";
    enableZshIntegration = true;
    extraPackages = with pkgs; [
      xdg-utils
      libarchive
      p7zip
      zip
      (
        if osConfig != null && (osConfig.nixDots.apparmor.applications.unzip.package or null) != null
        then osConfig.nixDots.apparmor.applications.unzip.package
        else pkgs.unzip
      )
    ];
    settings = import ./settings.nix;
    keymap = import ./keymap.nix;
    initLua = ''
      -- Core plugins
      require("full-border"):setup()
      require("starship"):setup({ show_right_prompt = true })
      require("git"):setup()

      -- Bunny bookmarks
      require("bunny"):setup({
          hops = {
              { key = "~", path = "~", desc = "Home" },
              { key = "d", path = "~/Downloads", desc = "Downloads" },
              { key = "D", path = "~/Desktop", desc = "Desktop" },
              { key = ".", path = "~/Git/configs/nix-dots", desc = "nix-dots" },
              { key = "c", path = "~/.config", desc = "~/.config" },
              { key = "p", path = "~/Pictures", desc = "Pictures" },
              { key = "P", path = "~/Projects", desc = "Projects" },
              { key = "v", path = "~/Videos", desc = "Videos" },
              { key = "m", path = "~/Music", desc = "Music" },
              { key = "t", path = "/tmp", desc = "/tmp" },
              { key = "/", path = "/", desc = "Root (/)" },
              { key = "e", path = "/etc", desc = "/etc" },
              { key = "M", path = "/run/media", desc = "Media mounts" },
          },
      })

      -- Add a user and host prefix to the header.
      Header:children_add(function()
          if ya.target_family() ~= "unix" then
              return ui.Line {}
          end
          return ui.Span(ya.user_name() .. "@" .. ya.host_name() .. ":"):fg("blue")
      end, 500, Header.LEFT)

      -- Show the symlink target beside the filename.
      function Status:name()
          local h = self._tab.current.hovered
          if not h then
              return ui.Line {}
          end

          local linked = ""
          if h.link_to ~= nil then
              linked = " -> " .. tostring(h.link_to)
          end
          return ui.Line(" " .. h.name .. linked)
      end

      -- Add a size and modification-time linemode.
      function Linemode:size_and_mtime()
          local time = math.floor(self._file.cha.mtime or 0)
          if time == 0 then
              time = ""
          elseif os.date("%Y", time) == os.date("%Y") then
              time = os.date("%b %d %H:%M", time)
          else
              time = os.date("%b %d  %Y", time)
          end

          local size = self._file:size()
          return string.format(
              "%s  %s",
              size and ya.readable_size(size) or "  -  ",
              time
          )
      end
    '';
    plugins = {
      archive = ./plugins/archive.yazi;
      bunny = ./plugins/bunny.yazi;
      bypass = ./plugins/bypass.yazi;
      chmod = ./plugins/chmod.yazi;
      full-border = ./plugins/full-border.yazi;
      git = ./plugins/git.yazi;
      mount = ./plugins/mount.yazi;
      smart-enter = ./plugins/smart-enter.yazi;
      starship = ./plugins/starship.yazi;
    };
  };
}
