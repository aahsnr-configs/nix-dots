# Setting up NixOS

## TODO

- [ ] Determine if there a cli, tool or a custom way to ingest files and feed the context to the LLM for the task in the prompt

- [x] Analyze the emacs module to determine if there is a more elegant way to setup

- [x] Is gcmh really needed for nix managed emacs config.

- [x] Add umask=0077 on /boot + DNSOverTLS = "true"

- [x] Audit/test the nftables firewall + DoT (labs 6–7) and add PIA VPN via NetworkManager (WireGuard default, OpenVPN fallback, tray GUI; lab 8)

- [ ] `Important` t3-code home-manager code from https://github.com/nix-community/home-manager/blob/master/modules/programs/t3code.nix to develop my own paseo based default.nix file

- [ ] `Important`: A different kind of jupyter notebook workflow in emacs using org-edit special and interactive widgets as floating terminal or below:

┃ /btw what is the difference in scope between polymode, poly-
┃ org and lsp-org from https://emacs-lsp.github.io/lsp-
┃ mode/manual-language-docs/lsp-org/ Should I be working on that
┃ instead?
┃
┃ Called 9 tools (5 call_mcp_tool, 4 read_file)
┃
┃ • You care about non-Org formats (Markdown, Quarto/Rmd,
┃ LaTeX, Noweb) or eglot.
┃ • Note: if you also want real multi-file project LSP
┃ inside poly-org, polymode's LSP layer will still
┃ eventually need :tangle-aware virtual URI routing (not
┃ just whitespace masking).
┃ • Third option (if you only care about Org + eglot):
┃ • Skip both polymode and lsp-mode and build a focused
┃ Org virtual-document / pseudo-tangling bridge for
┃ built-in eglot (similar to the org-src-context-mode
┃ patch
┃ https://list.orgmode.org/orgmode/87bkqmdhqz.fsf@gmail.
┃ com idea, either inside C-c ' or inline via coordinate
┃ translation).
┃
┃
┃ Bottom line: If your actual daily need is "IDE/LSP inside
┃ Org Babel dotfiles/literate code", fixing all of polymode
┃ is massive overkill—lsp-org (or an Eglot equivalent) is
┃ the much cleaner target. If you genuinely want true inline
┃ multi-major-mode editing across Emacs, polymode is the
┃ right layer (lsp-org won't replace it).
┃
┃ (Note: I haven't run the approved parent plan from this
┃ side thread; switch back to the main thread if you want to
┃ pause or change direction.)

- [ ] Leave antigravity as is. Only add rtk plugin, keenable and keenable select and then selectively add the skills from. Add caveman as cli

- [ ] https://github.com/NixOS/nixpkgs/blob/master/lib/systems/architectures.nix

- [ ] `Important` Use the following nixos configurations for general purpose config files:
  - https://github.com/ryan4yin/nix-config
  - https://github.com/hlissner/dotfiles
  - https://github.com/anotherhadi/nixy
  - https://github.com/fufexan/dotfiles

- [x] Is there anything left to borrow from https://github.com/clementpoiret/nixos-config and https://github.com/ryan4yin/nix-config for security hardening my nix-dots project?
      _Answer_: 1. Immediate, zero-risk config win: umask=0077 on /boot + DNSOverTLS = "true" on aevora. 2. Biggest real-world security upgrade once on live NixOS: Lanzaboote Secure Boot + TPM2/PCR measured boot, followed by USBGuard on zephyrus.

- [x] `Important` [Ask:] What are the security related elements in nix-dots are? List and explain them to me in docs/Instructions.md file.

- [x] `Important` Finish the handoff tasks for antigravity module. Also determine if mcp configs, skills, etc., can be setup as well. (`modules/home/antigravity/plugins.nix` wires `agy-fast`, `rtk` hook+rule, `pdfvision` MCP, and curated on-demand skills from `ponytail`/`caveman`/`superpowers` under `~/.gemini/config/plugins/` without clobbering global `mcp_config.json`.)

- [x] Integrate paseo into nixos using a flake

- [ ] `Integrate repomix into antigravity`

- [ ] `Important`: Is there a tool that optimizes a prompt without the use of any LLM model?

- [ ] Find all the electron based apps in nix-dots and add `--ozone-platform=wayland` to their desktop launcher

- [ ] Add rules from https://github.com/asoji/AntigravityRules using the command `agy plugin install https://github.com/asoji/AntigravityRules`

- [ ] Determine if there is a way to add skills using
      npx co mmands like:
  - [ ] npx -y skills add https://github.com/captainflasmr/ollama-buddy --skill emacs-configuration-assistant

- [ ] Re-review the following modules in home:
  - [x] vscode
  - [x] texlive
  - [x] antigravity
  - [x] emacs

- [ ] Re-review the following modules in system:
  - [ ] network

## CURATED REGULAR SKILLS

---

- [ ] Setup https://github.com/Kyure-A/agent-skills-nix so that directories containing SKILL.md can be managed declaratively.

- [ ] `Ultra Important` Read and understand the following repositories. Add select skills from the following links:
  1. https://github.com/JuliusBrussee/caveman/tree/main/skills
  2. https://github.com/DietrichGebert/ponytail/tree/main/skills
  3. https://github.com/obra/superpowers/tree/main/skills
  4. https://github.com/vercel-labs/skills
  5. https://github.com/sickn33/agentic-awesome-skills
  6. https://github.com/ComposioHQ/awesome-claude-skills

You can look at https://github.com/VoltAgent/awesome-agent-skills but most of the skills listed are specific to the Company. So most of these skils are useless for me. So you can ignore almost most of it. Don't waste your tokens. However, I am mostly interest in Official Claude Skills and Skills by OpenAI

Then only select skills that have the following prioritiies: essential, recommended, suggested

- [ ] `Extremely Important`: The skills from https://github.com/NVIDIA/skills/tree/main/skillshttps://github.com/NVIDIA/skills/tree/main/skills mainly for the NVIDIA BioNemo but other tools may be useful

- [ ] `Extremely Important`: https://github.com/muratcankoylan/Agent-Skills-for-Context-Engineering might be useful later on

## SCIENTIFIC RESEARCH SKILLS

---

- [ ] `Recommended`: Look at https://github.com/Orchestra-Research/AI-Research-SKILLs. It provides comprehensive open-source library of AI research and engineering skills for any AI model.

- [ ] `Recommended`: Look at https://github.com/KalarisLabs/research-agent-skills. It provides: Turn any AI agent into a research co-scientist: 280+ open-source agent skills for literature reviews, hypotheses, experimental design, data analysis, paper writing, citation verification and peer review. Claude Code, Codex, Cursor, Gemini CLI and any Agent Skills harness. npx skills add KalarisLabs/research-agent-skills

- [ ] `Extremely Important`: I will look at https://github.com/K-Dense-AI/scientific-agent-skills myself instead of AI.

---

- [ ] https://github.com/NicolasMartalog/docweave-mcp might be useful for the following purpose: Generate PDFs from HTML, a URL or a template with JSON data, and extract text or Markdown from PDFs.

- [ ] Determine if there is a bridge that can be built to connect antigravity with gemini web app's tasks

- [ ] Learn how to setup pyrecrawl

- [ ] Integrate google collab collection into my vscode ide and antigravity ecosystem

- [ ] Will https://github.com/minipuft/claude-prompts-mcp work with antigravity? Ask gemini web

- [ ] Are there are any deterministic cli or tools for git related tasks instead of letting the llm model to do it?

- [ ] `Important`: Check https://github.com/MykytaStel/repopilot later.

---

- [x] Setup virtualbox and install qemu related stuff. And make sure these setup are complete. Use best practices.
- [x] Name it aevora in files and folders
- [x] Do you need proper nixos setup for signing to ai pro account for agy ecosystem.
- [x] Setup antigravity, antigravity-cli and antigravity-ide using https://github.com/jacopone/antigravity-nix as as home-manager module with a folder named antigravity in ./module/home/ .Flake must be used.
- [x] Setup rclone with google drive in nixos
- [x] Learn from https://github.com/alisonjenkins/nix-config and https://github.com/alisonjenkins/neovim-nix-flake how to setup CI/CD workflow using Option A from 06 / IMPLEPENTATION as some sort of reference. Basically I want GitHub supplies hosted CI runners and Cachix supplies a hosted binary cache. As a result I can test my nixos dots in github without installing nixos
- [x] Read and understand all the files at kickstart.nvim from https://github.com/nvim-lua/kickstart.nvim. You must read and understand the whole docs from https://nix-community.github.io/nixvim/ to write this neovim config using nixvim. There are also example links to neovim config files using nixvim in this page: https://nix-community.github.io/nixvim/user-guide/config-examples.html . You must ingest all the neovim configurations in this page except kickstart.nvim with the owner JMartJonesy since it is identical to an older version of nixvim. Then only use the config files are no older than 6 months. Then write this neovim configuration from scratch as a home-manager module in ./modules/home/ in a folder called nvim. This configuration just a starting point that will later be extended using nixvim. If you find something in the config examples that might be useful to me and extend my neovim config, you must first ask me because I need to approve it. Use keenable and keenable select for your research. You are not allowed to use extraConfigLuaPre, extraConfigLua, and xdg.configFile. You are also not allowed to use extraPlugins if there is another way to install plugins using nixvim. Every piece of configuration line must be in the form of a nix config line and you must verify this with nixvim docs.
- [x] need to know where FHS may be required: `Answer:` Only when the nixpkg is expecting a binary in the normal location.
- [x] Integrate https://github.com/numtide/llm-agents.nix and install kilocode-cli, opencode2, oh-my-opencode, t3code-desktop, zcode, plannonator, nono, skills (investigate), pdfvision, rtk from it.
- [x] Write a separate home-manager module for topgrade in ./modules/home/ directory in a topgrade named folder
- [x] Write separate home-manager modules for asdf, pixi, uv in ./modules/home/ directory in their respective named folders. Go through https://home-manager-options.extranix.com/ and their respective upstream sources. Use exa and context7 whereever and whenever needed for websearch and docsearch. You don't have to ask my permissions.
- [x] Remove skills package llm-agents.nix
- [x] I need you create a separate flake and nix setup in in a new github repo with automatic updates using github workflows. This new github repo should be stored ~/Git/configs. You are allowed to work in that directory while codex remains in the current directory. Use gh to setup everything but you will need me to git push. You will also need to git stage and write a comprehensive git commit for this new github repo. Then this same github repo with its own flake will then be used in my nix-dots repository. These are the following packages I want to add for this github repository and will need to get the latest version from upstream, but do not use aur as the upstream - only the official upstream sources are allowed:
  - appflowy
  - bitwardwen
  - distroshelf
  - ferdium
  - jupyterlab-desktop
  - obsidian
  - onlyoffice-desktopeditors
  - podman-desktop
  - ticktick
  - zcode

Since we are not configuring any of the above packages, the tree structure and workflow from https://github.com/jacopone/antigravity-nix might be a good start to get all the packages installed from their official upstream sources. But automatic update using github workflow is our top priority. Only x86_64-linux is needed. And use keenable for docs and web search.

- [x] Read and understand https://github.com/xddxdd/nix-cachyos-kernel . Then setup and install cachyos kernel and nvidia gpus using this link as a flake. Make sure the setup is complete. And I am not interested in zfs.

- [x] Use `disk_setup-arch.md` and `ssd-identifiers.txt` as source-of-truth files to understand how I want my disks filesystem to be setup. But keep in mind that the disk_setup-arch.md file is optimized for an arch linux system and you need to optimize the disk filesystem for NixOS instead. Use disko from https://github.com/nix-community/disko to setup the disks configurations. And use identifiers from `ssd-identifiers.txt` instead of UUID to make the the process of disko setup more reproducible. Use the config files from the following nixos configurations in github as references for luks and btrfs. Also research on lvm as well. Since I want to use full-disk encryption, you also need to decide on how to partition the boot drive(s) and what bootloader to use. You can use systemd-boot, grub or limine.

- [x] Use stylix to setup tokyonight colorscheme

- [x] Confirm that nix-dots has a complete podman and distrobox setup. If not make the setup complete.

- [x] Setup bees for my nixos setup

- [x] Setup bat-extras in the existing bat module in ./modules/home/ directory

- [x] Determine how power management is setup in nix-dots

- [x] `Important:` Add bazzite's gaming related features to nix-dots. Perform proper research for this task.

- [x] `Important:` Setup impermanence for nix-dots Use it to manage all secrets using; use my custom git setup from the bash script git-setup as a reference for secrets that needs to managed. There might be other secrets that need protecting. You also have to determine that. Read and understand the following nixos configuration repos. Use the config files as references agenix setups:

  - https://github.com/ryanbas21/nixos-configuration
  - https://github.com/ryan4yin/nix-config

- [x] `Important`: Setup noctalia-shell for noctalia.dev, noctalia-greeter, and luciole. You must use flakes and home-manager for these setups

  1.  For setting up noctalia-shell, read and understand from docs in https://docs.noctalia.dev/noctalia/ . Make sure to install v5 of noctalia-shell. More importantly read and understand at most of the files that contain config files in /var/home/ahsan/.local/state/noctalia so that you can write the noctalia-shell module. Look at the attached screenshot, which is the noctalia-shell config I want to have. You must use custom nix code and nix syntax for configuring noctalia-shell. The custom noctalia-shell module will be located in ./modules/home as shell.nix in noctalia folder in ./modules/home. Determine if it is possible to install plugins using nix as well. If yes, then install the plugins I alread have in ~/.local/state/noctalia using nix.

  2.  For noctalia-greeter, read and understand its docs from https://docs.noctalia.dev/greeter/ .And the nix file will be greeter.nix in ./modules/home noctalia as well. You must use custom nix code and nix syntax for configuring noctalia greeter. Finally the noctalia greeter must sync with noctalia shell itself.

  3.  Finally for luciole read and understand its docs from https://docs.noctalia.dev/luciole/settings/. The nix file will be luciole.nix in ./modules/home/noctalia as well. You must use custom nix code and nix syntax for configuring luciole.

- [ ] `Important`: Install the latest texlive packages from their upstream sources. But the packages must go through nix when being installed from upstream sources. Determine how to do that.

- [x] Determine how useful nixpak from https://github.com/nixpak/nixpak will be with respect to the whole nix-dots project. Use keenable and keenable select. nixpak implementation not complete yet.

- [x] Write a comprehensive auditd setup

- [x] Setup zoom in nixos

- [x] Also add repomix, appflowy, bazaar, blender, brave-origin

- [x] Setup hp printer in nixos

- [x] Properly setup my new emacs configuration in nix. Use some emacs.nix code from hilsner

## Configs to Port

Look at $HOME and $HOME/.config and port the following config files to NixOS

- [x] ~/.zshrc
- [x] atuin
- [x] bat + bat-extras
- [x] cava
- [x] direnv
- [x] fastfetch
- [x] fd
- [x] fzf
- [x] gh
- [x] ghostty
- [x] git
- [x] imv
- [x] kitty
- [x] lazygit
- [ ] mise
- [x] noctalia
- [x] tealdeer
- [x] tmux
- [x] yazi
- [x] zathura
- [x] starship
- [x] topgrade

## Flakes to write

- [ ] Astronvim

## Plugins

- [ ] agy-fast + rtk + billion-context + caveman-cli only

- [x] token-optimizer [https://github.com/alexgreensh/token-optimizer] `TODO` Determmine if token-optimizer add any benefit alongside agy-fast + rtk + billion-context. [Answer:] token-optimizer cannot be used since it is in beta for antigravity.

---

---

---

# Top 3 Agent Skills for Emacs Lisp & Emacs Configuration

These three skills cover distinct layers—idiomatic Emacs Lisp code quality, Emacs configuration and debugging, and live Emacs introspection—without duplicating instructions in your context window.

---

## 1. `emacs-lisp` (`jkitchin/skillz` / `jkitchin/knowhow`)

**Best for:** Writing idiomatic Emacs Lisp

Enforces Bozhidar Batsov's Emacs Lisp Style Guide, including lexical binding headers, package-prefixed public symbols, `defcustom`, autoload cookies, macro `declare` forms, docstrings, and graceful error handling. Beyond its 18.1 KB `SKILL.md`, it bundles a 10.6 KB `QUICK_REFERENCE.md` and four working `.el` templates (`library-functions.el`, `major-mode.el`, `minor-mode.el`, and `package-template.el`), and holds a Grade A (100/100) security scan on Skills Directory.

- **Install:**
  ```bash
  npx -y skills add jkitchin/skillz --skill emacs-lisp
  ```
  _(Alternatively installable via `jkitchin/knowhow`)_
- **Links:**
  - [Skills Directory Audit & Preview](https://www.skillsdirectory.com/skills/jkitchin-emacs-lisp)
  - [GitHub (`jkitchin/knowhow`)](https://github.com/jkitchin/knowhow)

---

## 2. `emacs-configuration-assistant` (`captainflasmr/ollama-buddy`)

**Best for:** Configuring and debugging Emacs

Fills the configuration gap that pure language-style skills skip, holding a Grade A rating on Skills Directory. Because `captainflasmr` maintains modular skills inside `.agents/skills/`, you can install just `emacs-configuration-assistant` and optionally add `elisp-debugging-guide` from the same repository without pulling in unrelated skills.

- **Install:**
  ```bash
  npx skills add https://github.com/captainflasmr/ollama-buddy --skill emacs-configuration-assistant
  ```
- **Links:**
  - [GitHub (`captainflasmr/ollama-buddy`)](https://github.com/captainflasmr/ollama-buddy)
  - [Skills Directory (`emacs-configuration-assistant`)](https://www.skillsdirectory.com/skills/captainflasmr-emacs-configuration-assistant)
  - [Optional Companion: `elisp-debugging-guide/SKILL.md`](https://github.com/captainflasmr/ollama-buddy/blob/main/.agents/skills/elisp-debugging-guide/SKILL.md)

---

## 3. `xenodium/emacs-skills` (`describe` + `emacsclient`)

**Best for:** Grounding the agent in your live Emacs instance

Instead of letting the agent guess APIs or keybindings from training data, the lightweight 25-line `describe` skill runs a bundled helper (`agent-skill-describe.el`) via `emacsclient --eval` to query your running Emacs instance across functions, variables, faces, key bindings, `apropos`, `info`, and `shortdoc` in a single call. Pair it with the repo's auto-activating `emacsclient` skill so the agent always targets your live daemon rather than spawning separate `emacs` processes.

> **Tip:** Since the repository also includes unrelated charting and macOS/Xcode skills, cherry-pick only the `skills/describe` and `skills/emacsclient` directories (plus `skills/open` or `skills/select` if you want direct buffer/region jumping) into your skills folder.

- **Install:**
  ```bash
  git clone --depth 1 https://github.com/xenodium/emacs-skills.git
  # Copy skills/describe and skills/emacsclient into your .agents/skills/ directory
  ```
- **Links:**
  - [GitHub (`xenodium/emacs-skills`)](https://github.com/xenodium/emacs-skills)
  - [`skills/describe/SKILL.md`](https://github.com/xenodium/emacs-skills/blob/main/skills/describe/SKILL.md)

---

## How They Work Together

Together, `xenodium`'s `describe` and `emacsclient` verify what actually exists in your installed Emacs environment, `emacs-configuration-assistant` handles init structure and troubleshooting, and `jkitchin`'s `emacs-lisp` keeps every generated snippet or package compliant with modern Elisp conventions.

---

---

---

# Token Efficiency.

Effective token optimization in **Google Antigravity** (IDE, Desktop 2.0, and `agy` CLI) comes down to one constraint: **cut redundant input tokens without breaking provider prompt caching, stripping debugging signal, or bloating the system prompt with extra MCP schemas.** Many widely advertised "token savers" fail this test—either invalidating KV prompt caches by rewriting earlier turns or injecting thousands of schema tokens on every turn.

Below are the highest-signal Antigravity plugins, hooks, and MCP tools that measurably reduce token bleed and duplicate reads without degrading model reasoning, followed by non-conflicting stacks that work cleanly together.

---

## Best Verified Extensions, Plugins & Tools for Antigravity

| Tool                                       | Type                              | Primary Problem Solved                                       | Safe for LLM Quality & Cache?                                        |
| ------------------------------------------ | --------------------------------- | ------------------------------------------------------------ | -------------------------------------------------------------------- |
| **Tokenade** (`@tokenade/cli`)             | Local Rust hook & MCP wrapper     | Duplicate file reads, noisy CLI/MCP output, stale context    | **Yes.** Lossless hash-recoverable folding; cache-aware compaction.  |
| **agy-fast** (`INK-Q/agy-fast`)            | Native Antigravity MCP plugin     | Multi-turn token bleed from serial searches/reads/edits      | **Yes.** Non-invasive; uses prompt-cache prefix alignment.           |
| **TokenMS v2** (`harshnexx/tokenms`)       | Local MCP context resolver        | Duplicate symbol reads, agent retry loops, MCP schema bloat  | **Yes.** Prefix-stable assembly keeps KV cache warm; 7-tool surface. |
| **RTK** (`rtk-ai/rtk`)                     | Local Rust `PreToolUse` CLI proxy | Massive terminal output bleed (`git`, tests, builds, Docker) | **Yes.** Deterministic structural filtering; under 10ms overhead.    |
| **agy-context** (`ahmetdotsh/agy-context`) | Native Antigravity sidecar UI     | Blind token bleed & hidden prompt-cache misses               | **Yes.** 100% local observability; adds **zero** tokens to prompts.  |
| **Antigravity Token Visualizer**           | Open VSX IDE extension            | Catching per-turn token spikes from large file reads         | **Yes.** Reads local `.gemini` logs out-of-band; zero prompt impact. |
| **antigravity-token-optimizations**        | Rules & schema templates          | Static per-turn startup bloat in `AGENTS.md` / MCP configs   | **Yes.** Pure configuration hygiene; zero runtime overhead.          |

---

### 1. All-in-One Compaction & Deduplication: **Tokenade**

- **How it works:** A local Rust binary that attaches to Antigravity's lifecycle hooks and wraps third-party MCP servers.
- **What it fixes:**
- **Duplicate reads:** If the agent re-reads a file already in context, Tokenade returns a compact reference—or only the diff if the file changed.
- **Token bleed:** Folds verbose test suites, build logs, `git`/`docker`/`kubectl` output, raw web fetches, and oversized MCP responses _before_ they reach the model.
- **Zero signal loss:** Every folded block gets a hash and stays on disk; if the LLM genuinely needs the exact raw lines, `tokenade expand-ref` restores them verbatim.
- **Code intelligence:** Includes `map`, `skeleton`, `query`, and `impact` tools so the agent inspects structure instead of dumping entire files.

- **Benchmark nuance:** Tokenade ranked #1 on the open Token-Harness Optimizer Leaderboard (THOL) with a **39% total session cost reduction** on long tasks (over 200k tokens). Note transparently that THOL is maintained by Tokenade's author and was benchmarked on Claude Code rather than Antigravity directly, though its harness and raw data are public.

### 2. Native Antigravity Accelerators (Pick One—Do Not Stack Both)

Installing multiple codebase-indexing MCP servers simultaneously inflates your per-turn tool schema overhead and confuses model routing. Choose the one that fits your workflow:

- **`agy-fast` (`INK-Q/agy-fast`) — Most mature Antigravity-native option**
- Zero-dependency TypeScript/ESM plugin built specifically for Antigravity CLI, Desktop 2.0, and IDE (3.7k+ GitHub stars).
- Batches code searches, symbol outlines, and multi-file edits into single tool calls, reducing LLM turns by roughly 34%, token quota burn by roughly 31%, and upload traffic by roughly 40% without breaking Antigravity's native UI or diffs.
- Includes prompt-cache prefix alignment and validates cleanly via `agy plugin validate --strict`.

- **`TokenMS v2` (`harshnexx/tokenms`) — Best architecture for duplicate prevention & cache protection**
- Local MCP context resolver built specifically to stop quota drain on Antigravity and Gemini.
- **Prefix-stable context assembly:** Separates context into a deterministically sorted static prefix (repo map + outlines) and an append-only suffix so online KV prompt caching stays warm across turns.
- **SQLite Delta Ledger & Loop Guard:** Tracks which symbols have already been sent in the current session so unchanged code is never re-sent, and flags when an agent loops on the same failing action.
- **Low "tools tax":** Exposes only 7 core tools by default and loads secondary tools on demand via `discover_tools` + `dispatch`, plus runs long builds asynchronously and distills logs into under-400-token failure summaries.
- _Caveat:_ Very recent release (v2 launched December 2026) with author-reported 40–50% quota savings rather than third-party benchmarks yet.

### 3. Lightweight Shell Output Filtering: **RTK (Rust Token Killer)**

- **How it works:** A single statically-linked Rust binary (`rtk init -g`) that registers a `PreToolUse` hook in Google Antigravity, transparently rewriting shell calls through 100+ deterministic command filters (`git`, `pytest`, `jest`, `vitest`, `cargo test`, `tsc`, `eslint`, `docker`, `kubectl`).
- **Why it won't hurt LLM reasoning:** It does not summarize with a smaller model or rewrite conversation history. Instead, it collapses noise structurally (e.g., summarizing passing tests into a count while preserving exact failure stack traces) with under 10ms of latency. Includes local SQLite analytics via `rtk gain` and `rtk discover`.
- **Limitation:** Intercepts Bash/shell tool calls only—it does not intercept Antigravity's built-in file read or grep tools.

### 4. Zero-Token Observability (Essential for Stopping Silent Bleed)

You cannot verify whether an optimizer is helping or accidentally breaking your prompt cache without live visibility:

- **`agy-context` (`ahmetdotsh/agy-context`):** Native Antigravity sidecar plugin that runs 100% locally with zero token overhead. It breaks down live context window consumption by MCP schemas, rules, skills, compaction savings, and **prompt cache efficiency**.
- **`Antigravity Token Visualizer` (`Akaitougarashi/antigravity-token-viz` on Open VSX):** Lightweight IDE sidebar that parses Antigravity's local `.gemini` `.pb` logs to graph session growth and display exact per-turn deltas (e.g., spotting a sudden `+40,000` spike from an accidental lockfile or log read).

### 5. Baseline Prompt Hygiene (`AGENTS.md` & Lazy Skills)

- **`antigravity-token-optimizations` (`aj1126/antigravity-token-optimizations`):** Provides trimmed `AGENTS.md`, `SKILL.md`, and MCP schema templates.
- **Built-in Antigravity optimization:** Antigravity only loads the _name and description_ of enabled plugin skills at session startup, pulling the full `SKILL.md` body on demand. Moving task-specific instructions (e.g., migration guides, test conventions, deployment checklists) out of always-on `AGENTS.md` rules into on-demand skills eliminates recurring baseline token burn on every turn.

---

## Recommended Combinations (How to Pair Them Without Conflicts)

Stacking overlapping optimizers causes duplicate `PreToolUse` hook conflicts and inflates MCP tool definitions. Pick **one** of these two clean stacks:

### Stack A: Comprehensive & Low-Maintenance (Best for Most Users)

1. **Tokenade** — handles shell compaction, file-read deduplication, MCP payload folding, and code skeletons in one place.
2. **`agy-context`** — zero-token sidecar to verify your prompt cache hit rate stays high and inspect MCP schema size.
3. **Lean `AGENTS.md` + on-demand `SKILL.md` skills** — eliminates static startup bloat.

- _Skip RTK and extra code-search MCPs in this stack_—Tokenade already covers both layers, and doubling up hooks adds friction without extra savings.

### Stack B: Antigravity-Native & Modular (Best for Power Users / Large Monorepos)

1. **`agy-fast`** _(or **`TokenMS v2`** if you specifically want SQLite symbol deduplication and loop detection)_ — handles batched code discovery, symbol outlines, and prefix-stable context.
2. **`RTK`** — cleanly complements `agy-fast` by compacting all terminal/test/git command outputs via `PreToolUse` hooks.
3. **`agy-context`** (or **Antigravity Token Visualizer**) — monitors cache efficiency and per-turn spikes.

---

## Optimizers & Patterns That Can Backfire (Avoid or Use Selectively)

- **In-place history compressors that break prompt caching:** Proxy tools that dynamically rewrite or prune earlier conversation messages in non-cache-aware modes can make long sessions _more_ expensive. In third-party evaluations (Marmelab and THOL), Headroom's token-compression mode increased total session costs by **+32% to +52.8%** because mutating prefixes forced full uncached re-billing.
- **Aggressive "terse output" style skills (e.g., Caveman output mode):** While popular, JetBrains' benchmark of Caveman's terse output mode found only **8.5% fewer output tokens** while degrading task quality slightly more often than improving it (10 worse vs. 8 better across 82 tasks). In long coding sessions, _input context_—not assistant prose—dominates cost. If you use Caveman v4.0+, rely on its local log/JSON proxy rather than forcing truncated reasoning.
- **Installing all tools inside one-click bundlers (`tokless`):** `tokless` conveniently installs RTK, CodeGraph, Context-Mode, and Caveman for Antigravity in one command. Enabling all four simultaneously stacks multiple MCP schemas and terse-output rules—if you use it, pass selective flags (for example, `tokless --tools rtk,codegraph`).
- **`context-mode` via native Antigravity plugin install (check version first):** `mksglu/context-mode` is effective for sandboxing huge tool outputs out of context, but had a reported `spawn-cwd` compatibility issue when staged via `agy plugin install` in late November 2026—verify that fix is merged or wire it manually before relying on it in production.
