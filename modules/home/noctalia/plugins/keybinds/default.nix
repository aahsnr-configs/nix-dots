# Pure Nix store package for the local Noctalia v5 plugin source (`nixdots/keybinds`).
# Produces `$out/catalog.toml` + `$out/keybinds/{plugin.toml,panel.luau,launcher.luau,bindings.json,translations/en.json}`
# matching the exact layout of `inputs.noctalia-plugins`.
{pkgs}: let
  bindingsData = import ./bindings.nix;
  bindingsJson = pkgs.writeText "bindings.json" (builtins.toJSON bindingsData);
  catalogToml = pkgs.writeText "catalog.toml" ''
    # Auto-generated local plugin catalog for nix-dots.

    [[plugin]]
    id = "nixdots/keybinds"
    name = "Hyprland Keybindings"
    version = "1.0.0"
    updated_at = 1798548000
    added_at = 1798548000
    author = "nixdots"
    license = "MIT"
    icon = "keyboard"
    description = "Curated searchable Hyprland and hyprswhkd keybinding dashboard."
    plugin_api = 32
    tags = ["hyprland", "keybinds", "cheatsheet"]
  '';
in
  pkgs.runCommandLocal "noctalia-local-plugins" {} ''
    mkdir -p "$out/keybinds/translations"
    cp "${catalogToml}" "$out/catalog.toml"
    cp "${./plugin.toml}" "$out/keybinds/plugin.toml"
    cp "${./panel.luau}" "$out/keybinds/panel.luau"
    cp "${./launcher.luau}" "$out/keybinds/launcher.luau"
    cp "${bindingsJson}" "$out/keybinds/bindings.json"
    cp "${./translations/en.json}" "$out/keybinds/translations/en.json"
  ''
