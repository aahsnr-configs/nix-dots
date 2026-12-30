# Centralized declarative MCP server registry backed by Home Manager's native `programs.mcp`.
# Plain-English summary:
# - Defines shared standalone MCP servers once in `programs.mcp.servers` (starting with
#   `mcp-nixos` launched via cached `pkgs.uv` `uvx` so `nixos-rebuild` never pulls uncached
#   or Hydra-broken `python3.*-fastmcp` / `mcp-nixos` builds).
# - Consumed automatically by Antigravity (`programs.antigravity-cli.enableMcpIntegration = true`
#   into writable `~/.gemini/config/mcp_config.json`) and Kilo Code CLI (`modules/home/kilocode/`
#   into `~/.config/kilo/home-manager.json` via `KILO_CONFIG`).
# - Plugin-bundled Antigravity MCP servers (`agy-fast`, `agy-memory`, `keenable`,
#   `keenable-select`, `lean-ctx`, `pdfvision`) stay owned by `modules/home/antigravity/plugins.nix`
#   so Antigravity never loads duplicate server definitions.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.mcp;
  jsonFormat = pkgs.formats.json {};

  nixosServer = lib.optionalAttrs cfg.nixos.enable {
    nixos = {
      command = "${cfg.nixos.uvPackage}/bin/uvx";
      args = ["mcp-nixos"];
    };
  };
in {
  options.nixDots.mcp = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable centralized Home Manager `programs.mcp` server registry.";
    };

    nixos = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Register `mcp-nixos` (launched via `uvx mcp-nixos`) in `programs.mcp.servers` for NixOS/Home Manager/Nixpkgs lookup.";
      };

      uvPackage = lib.mkOption {
        type = lib.types.package;
        default = pkgs.uv;
        description = "Package providing `uvx` used to launch `mcp-nixos` without uncached nixpkgs Python builds.";
      };
    };

    extraServers = lib.mkOption {
      type = lib.types.attrsOf jsonFormat.type;
      default = {};
      description = "Additional shared MCP servers merged into `programs.mcp.servers`.";
    };
  };

  config = lib.mkIf cfg.enable {
    programs.mcp = {
      enable = true;
      servers = nixosServer // cfg.extraServers;
    };
  };
}
