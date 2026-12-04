# Shared Antigravity MCP servers (`~/.gemini/config/mcp_config.json`).
# Plain-English summary:
# - Uses Home Manager's `programs.antigravity-cli.mcpServers` (which supports `mutableSettings`
#   JSON5 deep-merging), so declarative MCP servers like `consensus` are always ensured without
#   wiping ad-hoc user or marketplace MCP entries added at runtime.
{
  config,
  lib,
  ...
}: let
  cfg = config.nixDots.antigravity;
in {
  config = lib.mkIf (cfg.enable && cfg.mcp.servers != {}) {
    programs.antigravity-cli.mcpServers = cfg.mcp.servers;
  };
}
