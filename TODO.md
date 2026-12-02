# Setting up NixOS

## TODO

- [x] Setup virtualbox and install qemu related stuff. And make sure these setup are complete. Use best practices.
- [x] Name it aevora in files and folders
- [x] Do you need proper nixos setup for signing to ai pro account for agy ecosystem.
- [ ] Do I need impermanence?
- [x] Setup antigravity, antigravity-cli and antigravity-ide using https://github.com/jacopone/antigravity-nix as as home-manager module with a folder named antigravity in ./module/home/ .Flake must be used.
- [x] Setup rclone with google drive in nixos
- [x] Learn from https://github.com/alisonjenkins/nix-config and https://github.com/alisonjenkins/neovim-nix-flake how to setup CI/CD workflow using Option A from 06 / IMPLEPENTATION as some sort of reference. Basically I want GitHub supplies hosted CI runners and Cachix supplies a hosted binary cache. As a result I can test my nixos dots in github without installing nixos
- [ ] `Ultra Important` only add select skills from caveman, ponytail and superpowers
- [x] Read and understand all the files at kickstart.nvim from https://github.com/nvim-lua/kickstart.nvim. You must read and understand the whole docs from https://nix-community.github.io/nixvim/ to write this neovim config using nixvim. There are also example links to neovim config files using nixvim in this page: https://nix-community.github.io/nixvim/user-guide/config-examples.html . You must ingest all the neovim configurations in this page except kickstart.nvim with the owner JMartJonesy since it is identical to an older version of nixvim. Then only use the config files are no older than 6 months. Then write this neovim configuration from scratch as a home-manager module in ./modules/home/ in a folder called nvim. This configuration just a starting point that will later be extended using nixvim. If you find something in the config examples that might be useful to me and extend my neovim config, you must first ask me because I need to approve it. Use keenable and keenable select for your research. You are not allowed to use extraConfigLuaPre, extraConfigLua, and xdg.configFile. You are also not allowed to use extraPlugins if there is another way to install plugins using nixvim. Every piece of configuration line must be in the form of a nix config line and you must verify this with nixvim docs.
- [ ] `Important` Use disko to setup lvm outside to combine both ssds and btrfs subvolume default layout inside. The two disks will setup full disk encryption but I will be applying it right in the first install. I need to make sure everything is correctly setup.
- [x] need to know where FHS may be required: `Answer:` Only when the nixpkg is expecting a binary in the normal location.
- [ ] Properly setup my new emacs configuration in nix. Use some emacs.nix code from hilsner
- [ ] Confirm that must have a complete podman and distrobox setup. If not make the setup complete.
- [ ] Use agenix to manage all secrets using gpg and ssh; use my custom git setup as a reference.
- [ ] Setup bees for my nixos setup
- [x] Write a separate home-manager module for topgrade in ./modules/home/ directory in a topgrade named folder
- [x] Write separate home-manager modules for asdf, pixi, uv in ./modules/home/ directory in their respective named folders. Go through https://home-manager-options.extranix.com/ and their respective upstream sources. Use exa and context7 whereever and whenever needed for websearch and docsearch. You don't have to ask my permissions.
- [ ] Setup bat-extras in the existing bat module in ./modules/home/ directory
- [x] Integrate https://github.com/numtide/llm-agents.nix and install kilocode-cli, opencode2, oh-my-opencode, t3code-desktop, zcode, plannonator, nono, skills (investigate), pdfvision, rtk from it.
- [x] Remove skills package llm-agents.nix
- [ ] Determine if ponytail, caveman and superpowers will the nix manager antigravity
- [ ] Setup https://github.com/Kyure-A/agent-skills-nix so that directories containing SKILL.md can be managed declaratively.
- [ ] Setup antigravity and ~/.gemini completely via nixos

- [ ] `Important` Use the config files from the following nixos configurations in github for luks, btrfs, and agenix setups:

  - https://github.com/ryanbas21/nixos-configuration
  - https://github.com/ryan4yin/nix-config

- [ ] `Important` Use the following nixos configurations for general purpose config files:
  - https://github.com/mitchellh/nixos-config
  - https://github.com/ryan4yin/nix-config
  - https://github.com/hlissner/dotfiles
  - https://github.com/anotherhadi/nixy
  - https://github.com/fufexan/dotfiles
  - https://github.com/Misterio77/Foundry
- [ ] `Important`: Check https://github.com/XNM1/linux-nixos-hyprland-config-dotfiles to make sure the hyprland config files are correctly setup for the lua configs

- [ ] `Important` Use https://github.com/clementpoiret/nixos-config and https://github.com/ryan4yin/nix-config for security hardening

- [ ] Determine if nixpak from https://github.com/nixpak/nixpak be useful

- [ ] Setup zoom in nixos
- [ ] Determine if any skills from https://github.com/vercel-labs/skills should be used.
- [ ] Also add repomix to package list

- [ ] I need you create a separate flake and nix setup in in a new github repo with automatic updates using github workflows. This new github repo should be stored ~/Git/configs. You are allowed to work in that directory while codex remains in the current directory. Use gh to setup everything but you will need me to git push. You will also need to git stage and write a comprehensive git commit for this new github repo. Then this same github repo with its own flake will then be used in my nix-dots repository. These are the following packages I want to add for this github repository and will need to get the latest version from upstream, but do not use aur as the upstream - only the official upstream sources are allowed:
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

- [ ] Use stylix to setup tokyonight colorscheme
- [ ] Setup hp printer in nixos
- [ ] Fix electron applications as well as (--ozone-platform=wayland )
- [ ] install my nixos system directly using one flake command

## Kernal and Storage Configuration

- [ ] I need the following storage configuration:

## Configs to Port

Look at $HOME and $HOME/.config and port the following config files to NixOS

- [ ] ~/.zshrc
- [ ] atuin
- [ ] bat + bat-extras
- [ ] cava
- [ ] direnv
- [ ] fastfetch
- [ ] fd
- [ ] fzf
- [ ] gh
- [ ] ghostty
- [ ] git
- [ ] imv
- [ ] kitty
- [ ] lazygit
- [ ] mise
- [ ] noctalia
- [ ] tealdeer
- [ ] tmux
- [ ] yazi
- [ ] zathura
- [ ] starship
- [x] topgrade

## Flakes to write

- [ ] Astronvim

## Plugins

- [ ] agy-fast + rtk + billion-context

- [ ] token-optimizer [https://github.com/alexgreensh/token-optimizer] `TODO` Determmine if token-optimizer add any benefit alongside agy-fast + rtk + billion-context
