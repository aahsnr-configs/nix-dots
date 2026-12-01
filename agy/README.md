# antigravity-desktop-nix

A flake for the **Antigravity 2.0 desktop app (the Hub, not the IDE)**:

- `packages.<system>.default` — the app (`antigravity-hub` from nixpkgs, pinned by this flake's lock)
- `homeManagerModules.default` — `programs.antigravity-hub.*`, declarative config for the app
- `nixosModules.default` — `programs.antigravity-hub.adminSettings`, a root-owned `/etc/antigravity/admin_settings.json`

Modeled on home-manager's `programs.antigravity-cli`, but for the desktop app.

## Use it from your NixOS flake

```nix
{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    antigravity-desktop = {
      url = "github:YOU/antigravity-desktop-nix";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.home-manager.follows = "home-manager";
    };
  };

  outputs = { nixpkgs, home-manager, antigravity-desktop, ... }: {
    nixosConfigurations.myhost = nixpkgs.lib.nixosSystem {
      system = "x86_64-linux";
      modules = [
        antigravity-desktop.nixosModules.default   # optional: system-wide admin_settings.json
        home-manager.nixosModules.home-manager
        {
          home-manager.users.youruser = {
            imports = [ antigravity-desktop.homeManagerModules.default ];

            programs.antigravity-hub = {
              enable = true;

              # ~/.gemini/config/config.json -> userSettings
              settings.useAiCredits = false;

              # ~/.gemini/config/mcp_config.json (shared with agy and the IDE)
              mcpServers.github.serverUrl = "https://api.githubcopilot.com/mcp/";

              # ~/.gemini/config/skills/<name>/SKILL.md
              skills.my-skill = ./skills/my-skill;

              # ~/.gemini/config/plugins/<name> -> your plugin directory
              plugins.my-plugin = ./plugins/my-plugin;
            };
          };
        }
      ];
    };
  };
}
```

`nix flake update antigravity-desktop` bumps the app along with the flake's nixpkgs pin.

## Options (`programs.antigravity-hub`)

| Option | Writes |
|---|---|
| `enable`, `package` | installs the app (default: this flake's package; `null` = config only) |
| `settings` | `userSettings` in `~/.gemini/config/config.json` |
| `extraConfig` | other top-level keys there (`gateway`, `models`, ...) |
| `mcpServers` | `~/.gemini/config/mcp_config.json` |
| `hooks` | `~/.gemini/config/hooks.json` |
| `skills` | `~/.gemini/config/skills/<name>/` |
| `plugins` | `~/.gemini/config/plugins/<name>` |
| `mutableSettings` (default `true`) | merge into writable files at activation instead of read-only symlinks |

NixOS-side: `programs.antigravity-hub.adminSettings` -> `/etc/antigravity/admin_settings.json`
(highest precedence, users cannot edit it; it lives in the world-readable Nix store, so no secrets).

## Notes and limits

- **Mutable by default.** The app rewrites `config.json` itself (and has been seen clearing
  `globalPermissionGrants`). With `mutableSettings = true`, declared keys are re-merged on every
  activation, undeclared keys are kept, arrays are replaced, and removing a declaration does not
  remove it from the file.
- **Don't set MCP servers in two places.** `programs.antigravity-cli.mcpServers` writes the same
  file; an assertion fires if both are set.
- **Unverified:** key names inside `userSettings` (Google publishes no schema), the `hooks.json`
  schema, and where the app stores the on/off state of installed plugins. Marketplace installs
  made in the app are plain folders in `~/.gemini/config/plugins/` and are not tracked by `plugins`.
- Tested by evaluation only (`nix flake check`); the activation script and the app itself were not run.
- `antigravity-hub` needs a nixpkgs that has it (unstable at time of writing).

## Does the app itself run on NixOS?

Not verified here. nixpkgs' `antigravity-hub` patches the bundled ELF files with `autoPatchelfHook`.
Reports of Google's agent backend failing to start on NixOS (`spawn ~/.gemini/bin/agy ENOENT`,
needs `nix-ld`) concern the **IDE**, which downloads that binary at runtime; I found no equivalent
report for the Hub, and no evidence either way that nixpkgs' Hub build runs cleanly.

If it doesn't, swap the package for the FHS-wrapped 2.0 app from `jacopone/antigravity-nix`
(its `default` output is the 2.0 app, not the IDE). The config module doesn't care which build you use:

```nix
inputs.antigravity-nix.url = "github:jacopone/antigravity-nix";
# ...
programs.antigravity-hub.package = inputs.antigravity-nix.packages.${pkgs.stdenv.hostPlatform.system}.default;
```

## Develop

```
nix flake check
```
