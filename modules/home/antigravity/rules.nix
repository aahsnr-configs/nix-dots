# Declarative global Antigravity user rules (`~/.gemini/AGENTS.md`).
# Shared automatically by both Antigravity CLI and Antigravity 2.0 Desktop App.
{
  config,
  lib,
  ...
}: let
  cfg = config.nixDots.antigravity;
in {
  config = lib.mkIf (cfg.enable && cfg.rules.enable) {
    programs.antigravity-cli.context.AGENTS = cfg.rules.agentsMd;
  };
}
