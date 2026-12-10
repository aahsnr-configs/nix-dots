# NixPak wrappers for Obsidian (multi-vault + community plugins hardened).
#
# Uses obsidian-home-bwrap.nix so vaults can only access explicitly allowlisted
# non-dot top-level directories under ~/, hiding 100% of dotfiles, secrets, and
# unlisted directories (~/.ssh, ~/.gnupg, ~/.config/*, ~/Git, /run/agenix, keyring).
{
  pkgs,
  mkNixPak,
  allowDirs ? ["Documents" "Notes" "Obsidian" "Pictures" "Downloads"],
}: let
  mkElectron = pkgs.callPackage ../modules/electron-app.nix {inherit mkNixPak;};

  # Compose obsidian-home-bwrap on top of primeEnvBwrap on hybrid Optimus hosts so
  # GPU offload env forwarding and on-demand /dev/nvidia* binds stay intact.
  obsidianBaseModule = {config, ...}: let
    baseBwrap =
      if config.nixDots.hybridOptimus && config.gpu.enable
      then config.nixDots.primeEnvBwrap
      else pkgs.bubblewrap;
    obsidianBwrap = import ../modules/obsidian-home-bwrap.nix {
      inherit pkgs baseBwrap allowDirs;
    };
  in {
    bubblewrap = {
      package = obsidianBwrap;
      env.OBSIDIAN_USE_WAYLAND = "1";
    };
  };

  # Only the online Obsidian variant binds host ~/.config/obsidian; obsidian-offline keeps
  # its own private ~/.var/app/md.obsidian.ObsidianOffline/config so Electron's SingletonSocket
  # cannot hand off offline launches into an already-running online Obsidian window.
  obsidianOnlineConfigModule = {sloth, ...}: {
    bubblewrap.bind.rw = [
      (sloth.mkdir (sloth.concat' sloth.homeDir "/.config/obsidian"))
    ];
  };
in {
  obsidian = mkElectron {
    package = pkgs.obsidian;
    appId = "md.obsidian.Obsidian";
    command = "obsidian";
    binName = "obsidian";
    desktopName = "Obsidian";
    desktopFile = "obsidian";
    icon = "obsidian";
    genericName = "Knowledge Base";
    comment = "Markdown knowledge base (NixPak sandboxed with pasta)";
    startupWMClass = "obsidian";
    categories = ["Office"];
    mimeTypes = ["x-scheme-handler/obsidian"];
    extraModules = [
      obsidianBaseModule
      obsidianOnlineConfigModule
    ];
    network = true;
    hostLoopback = false;
    tray = false;
    pulse = false;
  };

  obsidian-offline = mkElectron {
    package = pkgs.obsidian;
    appId = "md.obsidian.ObsidianOffline";
    command = "obsidian";
    binName = "obsidian-offline";
    desktopName = "Obsidian (Offline)";
    desktopFile = "obsidian-offline";
    icon = "obsidian";
    genericName = "Knowledge Base (Offline)";
    comment = "Markdown knowledge base (NixPak sandboxed, network disabled)";
    startupWMClass = "obsidian";
    categories = ["Office"];
    extraModules = [obsidianBaseModule];
    network = false;
    tray = false;
    pulse = false;
    includeAssets = false;
  };
}
