> **Status:** Comparison notes only. Active global skills are allowlisted in [`modules/home/skills/approved.nix`](modules/home/skills/approved.nix).

They will **not** conflict on filenames or skill IDs, but there is **moderate trigger overlap**—primarily because `nixos-btw` is an umbrella skill that triggers on `nix`, `nixos`, `flake`, and `home-manager`.

### Clickable Links

| Focus Area            | Direct `SKILL.md` Link                                                                                                             | Skill Directory                                                                                                                | Repository                                                          |
| --------------------- | ---------------------------------------------------------------------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------ | ------------------------------------------------------------------- |
| **Nix Code**          | [nix-language/SKILL.md](https://github.com/olafkfreund/nix-skills/blob/main/skills/nix-language/SKILL.md)                          | [skills/nix-language](https://github.com/olafkfreund/nix-skills/tree/main/skills/nix-language)                                 | [olafkfreund/nix-skills](https://github.com/olafkfreund/nix-skills) |
| **Home Manager**      | [home-manager/SKILL.md](https://github.com/olafkfreund/nix-skills/blob/main/skills/home-manager/SKILL.md)                          | [skills/home-manager](https://github.com/olafkfreund/nix-skills/tree/main/skills/home-manager)                                 | [olafkfreund/nix-skills](https://github.com/olafkfreund/nix-skills) |
| **NixOS & HM Config** | [nixos-btw/SKILL.md](https://github.com/iuliandita/skills/blob/main/skills/nixos-btw/SKILL.md)                                     | [skills/nixos-btw](https://github.com/iuliandita/skills/tree/main/skills/nixos-btw)                                            | [iuliandita/skills](https://github.com/iuliandita/skills)           |
| **`flake.nix`**       | [nix-flakes/SKILL.md](https://github.com/nhooey/nix-skills/blob/master/skills/nix-flakes/SKILL.md)                                 | [skills/nix-flakes](https://github.com/nhooey/nix-skills/tree/master/skills/nix-flakes)                                        | [nhooey/nix-skills](https://github.com/nhooey/nix-skills)           |

---

### Where Interference Can (and Won't) Happen

- **Hard collisions (None):** All four use distinct directory names and frontmatter `name` fields (`nix-language`, `home-manager`, `nixos-btw`, `nix-flakes`), so they coexist cleanly in the same skills folder.
- **`nix-language` vs. `home-manager` (None):** Both come from `olafkfreund/nix-skills` and are intentionally partitioned by upstream manual boundary—language semantics vs. Home Manager modules.
- **`nixos-btw` vs. `home-manager` (Highest overlap):** `nixos-btw` includes `'home-manager'` in its trigger list and ships its own 7 KB `references/home-manager-and-darwin.md`. On a Home Manager prompt, your agent may load **both** skills (burning extra context tokens) or pick `nixos-btw` instead of `olafkfreund`'s manual-grounded `home-manager` skill.
- **`nixos-btw` vs. `nix-flakes` (Moderate overlap):** Both trigger on `flake` / `flake.nix`. Their guidance rarely contradicts—`nixos-btw` focuses on operational flake commands (`nix flake update`, `nix flake check`) and NixOS wiring, while `nix-flakes` focuses on language-agnostic flake layout—but loading both simultaneously adds redundant context and can occasionally blend flake styles.
- **Installer management caveat:** `nhooey/nix-skills` provides `#reconcile` and `#purge` flake apps that clean up managed symlinks in the target skills folder. They only manage entries created by `agent-skill-flake`, but avoid mixing imperative installers (`npx skills`, `nix run ...#install`, manual `cp`) in the same directory; declarative installation via Home Manager or a single lockfile keeps paths clean.

### How to Eliminate Trigger Overlap

Add a short routing block to your global `AGENTS.md` or agent rules file so the router dispatches cleanly without double-loading:

```markdown
## Nix Skill Routing

- Pure Nix syntax, expressions, builtins, `lib`, or Nix debugging -> use `nix-language`.
- Home Manager options, user dotfiles, and HM modules -> use `home-manager` (use `nixos-btw` only for NixOS-vs-standalone HM integration boundaries).
- System-level NixOS (`configuration.nix`, `nixos-rebuild`, overlays, `sops-nix`, rollbacks, troubleshooting) -> use `nixos-btw`.
- Structuring or authoring generic `flake.nix` inputs/outputs -> use `nix-flakes`.
```

With those four lines in place, each skill stays in its lane and you get full coverage without conflicting instructions or wasted context.
