# Local Custom Agent Skills

Place personal skill directories containing a `SKILL.md` file here:

```text
modules/home/skills/local/<skill-name>/SKILL.md
```

**Strict allowlist rule:** Local skills are **NOT** auto-discovered or auto-enabled (`enableAll = false`).
To activate a local skill for Antigravity and/or Kilo Code CLI:

1. Add an explicit entry to [`../approved.nix`](../approved.nix) with:
   ```nix
   my-skill = {
     source = "local";
     agents = ["antigravity" "kilo"];
     license = "MIT";
     reviewedRev = "local";
     rationale = "Why this skill is approved globally.";
   };
   ```
2. Run `git add modules/home/skills/local/<skill-name>` so Nix flakes can see the files.
3. Validate with `nix build --no-link .#checks.x86_64-linux.eval-skills-home` before rebuilding.
