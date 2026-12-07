# Pillar 2: Sandboxed Editor & Toolchain Execution Checks.
# - `shell-scripts`: Builds custom Bash scripts (`git-setup`, syntax + `shellcheck` via `writeShellApplication`).
# - `emacs-batch-load`: Compiles upstream Elisp + `ar-emacs-config` and runs `emacs --batch`.
# - `nixvim-headless`: Boots built Nixvim headlessly and checks clean Lua startup.
# - `texlive-compile`: Compiles a real fixture `.tex` file with custom CTAN TeX Live.
# - `nix-lint`: Validates Nix formatting (`alejandra`) and dead code (`deadnix`) on `nix/`.
{
  self,
  pkgs,
  aevoraHm,
}: let
  inherit (pkgs) lib;

  shellScriptPkgs =
    (import ../../../modules/home/scripts {inherit pkgs;}).home.packages;

  # Pull the exact custom TeX Live env from `modules/home/texlive`.
  texPkgs = (import ../../../modules/home/texlive {inherit lib pkgs;}).home.packages;
  customTex = builtins.head texPkgs;

  sampleTex = pkgs.writeText "nixdots-smoke.tex" ''
    \documentclass{article}
    \usepackage{amsmath}
    \usepackage{hyperref}
    \begin{document}
    \section{nix-dots TeX Live Smoke Test}
    Inline math: $e^{i\pi} + 1 = 0$.
    \end{document}
  '';
in {
  shell-scripts =
    pkgs.runCommandLocal "check-shell-scripts" {
      nativeBuildInputs = [pkgs.gnugrep];
    } ''
      set -euo pipefail
      count=0
      declare -A bins
      for drv in ${lib.concatStringsSep " " (map (p: "${p}") shellScriptPkgs)}; do
        for bin in "$drv"/bin/*; do
          test -x "$bin"
          bins["$(basename "$bin")"]="$bin"
          count=$((count + 1))
        done
      done

      require_in_wrapper() {
        local script_name="$1"
        shift
        local path="''${bins[$script_name]:-}"
        test -n "$path" || { echo "ERROR: Missing packaged shell script: $script_name" >&2; exit 1; }
        for dep in "$@"; do
          grep -qE "export PATH=.*$dep" "$path" || {
            echo "ERROR: Shell script '$script_name' wrapper missing expected runtimeInput '$dep'" >&2
            exit 1
          }
        done
      }

      require_in_wrapper git-setup git openssh gawk diffutils coreutils gnugrep gh
      "''${bins[git-setup]}" --version | grep -q "^git-setup "
      "''${bins[git-setup]}" --help | grep -q "Usage: git-setup"

      for py_cmd in fconf fe ff fkill fp fssh rmi rmtmp screenshot se; do
        test -n "''${bins[$py_cmd]:-}" || { echo "ERROR: Missing packaged Python script: $py_cmd" >&2; exit 1; }
        "''${bins[$py_cmd]}" --help >/dev/null
      done
      test -n "''${bins[fetch-image]:-}" || { echo "ERROR: Missing packaged Python script: fetch-image" >&2; exit 1; }
      "''${bins[fetch-image]}" >/dev/null

      echo "SHELL_SCRIPTS_OK ($count script(s) syntax/shellcheck/runtimeInputs/CLI verified)" > "$out"
    '';

  emacs-batch-load =
    pkgs.runCommand "check-emacs-batch-load" {
      nativeBuildInputs = [aevoraHm.programs.emacs.finalPackage];
    } ''
      set -euo pipefail
      export HOME="$TMPDIR/home"
      export XDG_CONFIG_HOME="$HOME/.config"
      export XDG_CACHE_HOME="$HOME/.cache"
      export XDG_DATA_HOME="$HOME/.local/share"
      export XDG_STATE_HOME="$HOME/.local/state"
      export LSP_USE_PLISTS=true
      mkdir -p "$XDG_CONFIG_HOME/emacs" "$XDG_CACHE_HOME" "$XDG_DATA_HOME" "$XDG_STATE_HOME"
      cp "${aevoraHm.xdg.configFile."emacs/ar-nix-env.el".source}" "$XDG_CONFIG_HOME/emacs/ar-nix-env.el"
      cp "${aevoraHm.xdg.configFile."emacs/early-init.el".source}" "$XDG_CONFIG_HOME/emacs/early-init.el"
      cp "${aevoraHm.xdg.configFile."emacs/init.el".source}" "$XDG_CONFIG_HOME/emacs/init.el"
      emacs --batch \
        -l "$XDG_CONFIG_HOME/emacs/early-init.el" \
        -l "$XDG_CONFIG_HOME/emacs/init.el" \
        --eval '(progn (require (quote org)) (unless (featurep (quote mps)) (error "Expected MPS/IGC-enabled Emacs")) (message "EMACS_BATCH_OK"))' 2>&1 | tee "$out"
      if grep -q "Error (use-package):" "$out"; then
        echo "ERROR: One or more use-package blocks raised startup errors!" >&2
        exit 1
      fi
      grep -q "EMACS_BATCH_OK" "$out"
    '';

  nixvim-headless =
    pkgs.runCommand "check-nixvim-headless" {
      nativeBuildInputs = [aevoraHm.programs.nixvim.build.package];
    } ''
      set -euo pipefail
      export HOME="$TMPDIR/home"
      export XDG_CONFIG_HOME="$HOME/.config"
      export XDG_DATA_HOME="$HOME/.local/share"
      export XDG_STATE_HOME="$HOME/.local/state"
      export XDG_CACHE_HOME="$HOME/.cache"
      mkdir -p "$XDG_CONFIG_HOME" "$XDG_DATA_HOME" "$XDG_STATE_HOME" "$XDG_CACHE_HOME"
      nvim --headless +'lua print("NIXVIM_HEADLESS_OK")' +qall 2>&1 | tee "$out"
      grep -q "NIXVIM_HEADLESS_OK" "$out"
    '';

  texlive-compile =
    pkgs.runCommand "check-texlive-compile" {
      nativeBuildInputs = [customTex];
    } ''
      set -euo pipefail
      export HOME="$TMPDIR/home"
      export TEXMFVAR="$TMPDIR/texmf-var"
      mkdir -p "$HOME" "$TEXMFVAR" work "$out"
      cp "${sampleTex}" work/smoke.tex
      cd work
      pdflatex -interaction=nonstopmode -halt-on-error smoke.tex
      test -s smoke.pdf
      cp smoke.pdf "$out/smoke.pdf"
    '';

  nix-lint =
    pkgs.runCommandLocal "check-nix-lint" {
      nativeBuildInputs = [pkgs.alejandra pkgs.deadnix];
    } ''
      set -euo pipefail
      alejandra --check \
        "${self}/flake.nix" \
        "${self}/nix" \
        "${self}/pkgs" \
        "${self}/overlays" \
        "${self}/tests" \
        "${self}/hosts/default.nix" \
        "${self}/modules/system/nix/default.nix" \
        "${self}/modules/system/nix/cache-server.nix" \
        "${self}/modules/home/scripts/default.nix" \
        "${self}/modules/home/skills" \
        "${self}/modules/home/opencode"
      deadnix --fail \
        "${self}/flake.nix" \
        "${self}/nix" \
        "${self}/pkgs" \
        "${self}/overlays" \
        "${self}/tests" \
        "${self}/hosts/default.nix" \
        "${self}/modules/system/nix/default.nix" \
        "${self}/modules/system/nix/cache-server.nix" \
        "${self}/modules/home/scripts/default.nix" \
        "${self}/modules/home/skills" \
        "${self}/modules/home/opencode"
      echo "NIX_LINT_OK" > "$out"
    '';
}
