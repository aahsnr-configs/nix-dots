# Focused local test suite for Antigravity and llm-agents Home Manager modules.
# Usage:
#   nix eval --impure --file tests/agent-home-modules.nix
#   nix-instantiate --eval --strict tests/agent-home-modules.nix
import ../nix/checks/contracts/agent-home-eval.nix {
  flake = builtins.getFlake (toString ../.);
}
