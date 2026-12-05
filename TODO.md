# Setting up NixOS

## TODO

- [ ] Determine if there a cli, tool or a custom way to ingest files and feed the context to the LLM for the task in the prompt

- [ ] Analyze the emacs module to determine if there is a more elegant way to setup

- [ ] Is gcmh really needed for nix managed emacs config.

- [ ] Add umask=0077 on /boot + DNSOverTLS = "true"

- [ ] Leave antigravity as is. Only add rtk plugin, keenable and keenable select and then selectively add the skills from

- [ ] https://github.com/NixOS/nixpkgs/blob/master/lib/systems/architectures.nix

- [ ] `Important` Use the following nixos configurations for general purpose config files:
  - https://github.com/ryan4yin/nix-config
  - https://github.com/hlissner/dotfiles
  - https://github.com/anotherhadi/nixy
  - https://github.com/fufexan/dotfiles
  -

- [x] Is there anything left to borrow from https://github.com/clementpoiret/nixos-config and https://github.com/ryan4yin/nix-config for security hardening my nix-dots project?
      _Answer_: 1. Immediate, zero-risk config win: umask=0077 on /boot + DNSOverTLS = "true" on aevora. 2. Biggest real-world security upgrade once on live NixOS: Lanzaboote Secure Boot + TPM2/PCR measured boot, followed by USBGuard on zephyrus.

- [x] `Important` [Ask:] What are the security related elements in nix-dots are? List and explain them to me in docs/Instructions.md file.

- [x] `Important` Finish the handoff tasks for antigravity module. Also determine if mcp configs, skills, etc., can be setup as well. (`modules/home/antigravity/plugins.nix` wires `agy-fast`, `rtk` hook+rule, `pdfvision` MCP, and curated on-demand skills from `ponytail`/`caveman`/`superpowers` under `~/.gemini/config/plugins/` without clobbering global `mcp_config.json`.)

- [ ] `Important`: Is there a tool that optimizes a prompt without the use of any LLM model?

- [ ] Find all the electron based apps in nix-dots and add `--ozone-platform=wayland` to their desktop launcher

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

- [ ] agy-fast + rtk + billion-context

- [x] token-optimizer [https://github.com/alexgreensh/token-optimizer] `TODO` Determmine if token-optimizer add any benefit alongside agy-fast + rtk + billion-context. [Answer:] token-optimizer cannot be used since it is in beta for antigravity.
