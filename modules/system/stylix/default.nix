# System-wide theming via Stylix (applies the Flamingo Haze color scheme,
# cursor, and fonts automatically across NixOS and Home Manager apps).
{pkgs, ...}: {
  stylix = {
    enable = true;
    autoEnable = true;
    # Temporary while locked stylix lags the nixpkgs/home-manager 27.05 release bump (Dec 2026).
    enableReleaseChecks = false;
    polarity = "dark";

    # Keep our custom Plymouth boot splash (square_hud in kernel/bootloader.nix)
    # instead of letting Stylix override boot.plymouth.theme with "stylix".
    targets.plymouth.enable = false;
    # Disable NixOS gtksourceview overlay (forces local rebuilds of gtksourceview4/5,
    # bazaar, pods, virt-manager, and input-remapper). Home Manager's gtksourceview
    # target still deploys stylix.xml under ~/.local/share/gtksourceview-*/styles/.
    targets.gtksourceview.enable = false;

    # Distinctive Flamingo Haze palette (Base16 + Base24) inlined from Flamingo-Haze.json.
    # base0D uses Flamingo Pink (mPrimary) so UI accents across GTK, Qt, Hyprland,
    # Zen Browser, btop, fzf, yazi, zathura, tmux, lazygit, Neovim, and Emacs are
    # unmistakably Flamingo Haze on Plum Charcoal (base00).
    base16Scheme = {
      scheme = "Flamingo Haze";
      author = "Ahsanur Rahman";
      base00 = "221d21"; # Plum Charcoal background (mSurface)
      base01 = "2b252a"; # Elevated surface / panels (mSurfaceVariant)
      base02 = "4a3a40"; # Rose-tinted selection (terminal.selectionBg)
      base03 = "60575e"; # Comments / muted (terminal.bright.black)
      base04 = "a99ba0"; # Secondary foreground (mOnSurfaceVariant)
      base05 = "d8c9cd"; # Primary foreground (mOnSurface)
      base06 = "efe2e2"; # Light foreground (terminal.bright.white)
      base07 = "efe2e2"; # Brightest foreground (terminal.bright.white)
      base08 = "e2a6ab"; # Rose red / errors (terminal.normal.red)
      base09 = "dfc4bc"; # Warm peach / constants (mSecondary)
      base0A = "dcc5a6"; # Warm sand / warnings (terminal.normal.yellow)
      base0B = "a9c2ab"; # Sage green / strings (terminal.normal.green)
      base0C = "a6c8c2"; # Dusty teal / support (terminal.normal.cyan)
      base0D = "f2cdcd"; # Flamingo Pink primary accent (mPrimary)
      base0E = "c9bcd9"; # Lavender Haze secondary accent (mTertiary)
      base0F = "eebccc"; # Dusty rose accent (terminal.normal.magenta)

      # Base24 extended slots
      base10 = "171215"; # Deepest plum shadow (mShadow)
      base11 = "171215"; # Deepest plum shadow (mShadow)
      base12 = "ecb6ba"; # Bright rose red (terminal.bright.red)
      base13 = "e8d7b8"; # Bright warm sand (terminal.bright.yellow)
      base14 = "bdd2bf"; # Bright sage green (terminal.bright.green)
      base15 = "b7d6d0"; # Bright dusty teal (terminal.bright.cyan)
      base16 = "b6c2e0"; # Bright soft blue (terminal.bright.blue)
      base17 = "f2cdcd"; # Bright flamingo pink (terminal.bright.magenta)
    };

    cursor = {
      package = pkgs.bibata-cursors;
      name = "Bibata-Modern-Ice";
      size = 14;
    };

    fonts = {
      monospace = {
        package = pkgs.nerd-fonts.jetbrains-mono;
        name = "JetBrainsMono Nerd Font";
      };
      sansSerif = {
        package = pkgs.inter;
        name = "Inter";
      };
      serif = {
        package = pkgs.noto-fonts;
        name = "Noto Serif";
      };
      emoji = {
        package = pkgs.noto-fonts-color-emoji;
        name = "Noto Color Emoji";
      };
      sizes = {
        applications = 13;
        terminal = 13;
        desktop = 11;
        popups = 11;
      };
    };

    opacity = {
      terminal = 0.95;
    };
  };
}
