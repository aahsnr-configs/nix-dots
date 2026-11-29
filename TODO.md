# Setting up NixOS

## TODO

- [ ] Named it aevora
- [ ] I need proper secrets management in nixos.
- [ ] Do you need proper nixos setup for signing to ai pro account for agy ecosystem.
- [ ] install my nixos system directly using one flake command
- [ ] maybe I need to setup a custom neovim setup
- [ ] need to know where FHS may be required.
- [ ] need proper secrets setup for ssh and gpg keys
- [ ] Setup btrfs file ecosystem
- [ ] I must have a complete podman and distrobox setup
- [ ] Use agenix to manage all secrets using gpg and ssh; use my custom git setup as a reference.
- [ ] Setup bees for my nixos setup
- [ ] Write a separate module for topgrade in ./modules/home/ directory in a topgrade named folder
- [ ] Write separate modules for asdf, pixi, uv in ./modules/home/ directory in their respective named folders
- [ ] Setup bat-extras in the existing bat module in ./modules/home/ directory
- [ ] Bubblewrap must be setup properly and integrated into the
- [ ] I need you create a separate flake and nix setup in github with automatic updates using github workflows for the aahsnr-work/application copr repo pkgs in /var/home/ahsan/Git/halcyon/copr/applications/pkgs. Use gh to setup everything but you will need me to git push. You will also need to git stage and write a comprehensive git commit for this new github repo. Then this same github repo with its own flake will then be used in my nix-dots repository. These are the following packages I want to add for this github repository and will need to get the latest version from upstream, but do not use aur as the upstream - only the official upstream sources are allowed:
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

Since we are not configuring any of the above packages, the tree structure and workflow from https://github.com/jacopone/antigravity-nix might be a good start to get all the packages installed from their official upstream sources. But automatic update using github workflow is our top priority. Only x86_64-linux is needed

- [ ] https://github.com/catppuccin/nix to create my own flake for nixos config files using tokyonight instead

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
- [ ] topgrade

## Flakes to write

- [ ] Astronvim
