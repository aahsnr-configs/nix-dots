# Curated VS Code extensions for nix-dots.
# Prefers `pkgs.vscode-extensions` (cached on cache.nixos.org + NixOS binary patches) where
# available, and pulls marketplace-only or fresher extensions (including `Google.google-antigravity`)
# from `inputs.nix-vscode-extensions` scoped strictly to the configured VS Code package version.
{
  inputs,
  pkgs,
  vscodeVersion ? pkgs.vscode.version,
}: let
  extOverlay = (inputs.nix-vscode-extensions.overlays.default pkgs pkgs).forVSCodeVersion vscodeVersion;
  mpRelease = extOverlay.vscode-marketplace-release;
  mpLatest = extOverlay.vscode-marketplace;

  pickMp = pub: name:
    if (mpRelease.${pub} or {}) ? ${name}
    then mpRelease.${pub}.${name}
    else if (mpLatest.${pub} or {}) ? ${name}
    then mpLatest.${pub}.${name}
    else throw "VS Code marketplace extension `${pub}.${name}` not found for VS Code ${vscodeVersion}";

  pickPkgOrMp = pub: name:
    if (pkgs.vscode-extensions.${pub} or {}) ? ${name}
    then pkgs.vscode-extensions.${pub}.${name}
    else pickMp pub name;
in [
  # --- AI Assistant (Google Antigravity only; Copilot is intentionally omitted & disabled) ---
  (pickMp "google" "google-antigravity")

  # --- Modal Editing & Doom Emacs Which-Key Leader Menu ---
  (pickPkgOrMp "vscodevim" "vim")
  (pickPkgOrMp "vspacecode" "whichkey")

  # --- Python & Jupyter Stack (Microsoft Pylance + Ruff + Debugpy + Jupyter) ---
  # `ms-toolsai.jupyter-keymap` is intentionally excluded so our pure Vim + Spacemacs
  # keymap in `keybindings.nix` owns 100% of notebook shortcuts without collisions.
  (pickPkgOrMp "ms-python" "python")
  (pickPkgOrMp "ms-python" "vscode-pylance")
  (pickPkgOrMp "ms-python" "debugpy")
  (pickPkgOrMp "charliermarsh" "ruff")
  (pickPkgOrMp "ms-toolsai" "jupyter")
  (pickPkgOrMp "ms-toolsai" "jupyter-renderers")
  (pickPkgOrMp "ms-toolsai" "vscode-jupyter-cell-tags")
  (pickPkgOrMp "ms-toolsai" "vscode-jupyter-slideshow")

  # --- Data Science & Markdown (TeX / LaTeX intentionally omitted for now) ---
  (pickPkgOrMp "ms-toolsai" "datawrangler")
  (pickPkgOrMp "mechatroner" "rainbow-csv")
  (pickPkgOrMp "yzhang" "markdown-all-in-one")

  # --- Nix, Direnv, Git & Code Quality ---
  (pickPkgOrMp "jnoortheen" "nix-ide")
  (pickPkgOrMp "mkhl" "direnv")
  (pickPkgOrMp "usernamehw" "errorlens")
  (pickPkgOrMp "eamodio" "gitlens")
  # Maintained MIT-licensed drop-in fork of abandoned `mhutchie.git-graph` (same `git-graph.view` command).
  (pickMp "erancihan" "vscode-git-graph")
  (pickPkgOrMp "tamasfe" "even-better-toml")

  # --- Remote Development & Rootless Podman Dev Containers ---
  (pickPkgOrMp "ms-vscode-remote" "remote-ssh")
  (pickPkgOrMp "ms-vscode-remote" "remote-containers")
]
