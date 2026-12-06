# Single-source-of-truth allowlist of explicitly approved global Agent Skills.
# Plain-English summary:
# - Only skills declared in this file are bundled into `~/.agents/skills`, listed in
#   Antigravity's `~/.gemini/config/skills.json` (`include_only`), and allowed in
#   OpenCode's v2 `permissions` rules.
# - Remote sources are SHA-pinned in `flake.nix`; `reviewedRev` is asserted at Nix eval
#   time so no upstream commit can silently land without a human diff review.
# - Local personal skills under `modules/home/skills/local/<name>/SKILL.md` are NOT
#   auto-enabled; add an explicit entry here with `source = "local"; reviewedRev = "local";`.
{
  # --- Nix & NixOS (`olafkfreund/nix-skills`) ---
  nix-language = {
    source = "nix-skills";
    agents = ["antigravity" "opencode"];
    license = "MIT";
    reviewedRev = "f5c8e8b3b3255e323e5b84192d0b6ed2e79ef4f4";
    rationale = "Pure Nix language syntax, builtins, laziness, derivations, and lib references.";
  };

  nix-workflow = {
    source = "nix-skills";
    agents = ["antigravity" "opencode"];
    license = "MIT";
    reviewedRev = "f5c8e8b3b3255e323e5b84192d0b6ed2e79ef4f4";
    rationale = "Nix CLI commands, dev shells, store path inspection, and build debugging.";
  };

  home-manager = {
    source = "nix-skills";
    agents = ["antigravity" "opencode"];
    license = "MIT";
    reviewedRev = "f5c8e8b3b3255e323e5b84192d0b6ed2e79ef4f4";
    rationale = "Home Manager module options, user dotfiles, and troubleshooting.";
  };

  nixos-operations = {
    source = "nix-skills";
    agents = ["antigravity" "opencode"];
    license = "MIT";
    reviewedRev = "f5c8e8b3b3255e323e5b84192d0b6ed2e79ef4f4";
    rationale = "NixOS rebuilds, generations, rollbacks, boot, and systemd operations.";
  };

  nixpkgs-development = {
    source = "nix-skills";
    agents = ["antigravity" "opencode"];
    license = "MIT";
    reviewedRev = "f5c8e8b3b3255e323e5b84192d0b6ed2e79ef4f4";
    rationale = "Nixpkgs packaging, overlays, overrides, and build helper APIs.";
  };

  # --- Core Engineering & Security Review ---
  ponytail = {
    source = "ponytail-skills";
    agents = ["antigravity" "opencode"];
    license = "MIT";
    reviewedRev = "ebd8654c2c627f721eb8f9c0d1bd4090a29f9e10";
    rationale = "On-demand YAGNI coding discipline (single SKILL.md, zero hooks/scripts) to cut generated code and output-token bloat without dropping validation, security, or tests.";
  };

  source-driven-development = {
    source = "addyosmani-agent-skills";
    agents = ["antigravity" "opencode"];
    license = "MIT";
    reviewedRev = "57d90c8b288b6d87787e6451f24af6e095ef4488";
    rationale = "Verify implementation decisions against primary official documentation.";
  };

  code-review-and-quality = {
    source = "addyosmani-agent-skills";
    agents = ["antigravity" "opencode"];
    license = "MIT";
    reviewedRev = "57d90c8b288b6d87787e6451f24af6e095ef4488";
    rationale = "Five-axis pre-merge code quality review (correctness, simplicity, architecture, security, performance).";
  };

  differential-review = {
    source = "trailofbits-skills";
    agents = ["antigravity" "opencode"];
    license = "CC-BY-SA-4.0";
    reviewedRev = "149d7b21f4067765b82e67029730b42d228ef4b4";
    rationale = "Security-focused differential diff review with blast-radius and git-blame analysis.";
  };
}
