# Declarative VS Code extensions sourced from `inputs.nix-vscode-extensions`
# scoped to the configured VS Code version, using `pkgs.vscode-extensions` only
# for native-binary extensions (`jupyter`, `debugpy`) that need NixOS ELF patches.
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

  # Prefer NixOS-patched nixpkgs build for native-binary extensions only when
  # the active VS Code version matches nixpkgs's un-overlaid vscode version
  # (falling back to version-matched nix-vscode-extensions when pkgs/lock.json
  # overlays vscode ahead of nixpkgs).
  nixpkgsVscodeVersion = pkgs.vscode.passthru.nixpkgsBaseVersion or pkgs.vscode.version;

  pickPatched = pub: name:
    if vscodeVersion == nixpkgsVscodeVersion && (pkgs.vscode-extensions.${pub} or {}) ? ${name}
    then pkgs.vscode-extensions.${pub}.${name}
    else pickMp pub name;
in [
  # --- AI Assistant (Google Antigravity only; Copilot is disabled) ---
  (pickMp "google" "google-antigravity")

  # --- Modal Editing & Which-Key Leader Menu ---
  (pickMp "vscodevim" "vim")
  (pickMp "vspacecode" "whichkey")

  # --- Python & Jupyter Stack (`ms-toolsai.jupyter-keymap` intentionally omitted) ---
  (pickMp "ms-python" "python")
  (pickMp "ms-python" "vscode-pylance")
  (pickPatched "ms-python" "debugpy")
  (pickMp "charliermarsh" "ruff")
  (pickPatched "ms-toolsai" "jupyter")
  (pickMp "ms-toolsai" "jupyter-renderers")
  (pickMp "ms-toolsai" "vscode-jupyter-cell-tags")
  (pickMp "ms-toolsai" "vscode-jupyter-slideshow")

  # --- Data Science & Markdown ---
  (pickMp "ms-toolsai" "datawrangler")
  (pickMp "mechatroner" "rainbow-csv")
  (pickMp "yzhang" "markdown-all-in-one")

  # --- Nix, Direnv, Git & Code Quality ---
  (pickMp "jnoortheen" "nix-ide")
  (pickMp "mkhl" "direnv")
  (pickMp "usernamehw" "errorlens")
  (pickMp "eamodio" "gitlens")
  (pickMp "mhutchie" "git-graph")
  (pickMp "tamasfe" "even-better-toml")

  # --- Remote Development & Rootless Podman Dev Containers ---
  (pickMp "ms-vscode-remote" "remote-ssh")
  (pickMp "ms-vscode-remote" "remote-containers")
]
