# Declarative VS Code extensions sourced from `inputs.nix-vscode-extensions`
# (`targetPlatform=linux-x64` VSIXs scoped to the active VS Code version), with
# targeted NixOS ELF/permission patches (`patchelf` + `chmod +x`) for extensions
# that ship native binaries or `.node` addons.
{
  inputs,
  lib,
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

  cppRpath = lib.makeLibraryPath [pkgs.stdenv.cc.cc.lib];
  dotnetRpath = lib.makeLibraryPath [
    pkgs.stdenv.cc.cc.lib
    pkgs.icu
    pkgs.openssl
    pkgs.zlib
  ];
  dynLinker = "${pkgs.stdenv.cc.bintools.dynamicLinker}";

  patchExt = ext: postInstallHook:
    ext.overrideAttrs (old: {
      nativeBuildInputs = (old.nativeBuildInputs or []) ++ [pkgs.patchelf];
      postInstall =
        (old.postInstall or "")
        + ''
          extDir="$(find "$out/share/vscode/extensions" -mindepth 1 -maxdepth 1 -type d | head -n1)"
          ${postInstallHook}
        '';
      passthru = (old.passthru or {}) // {nixDotsPatched = true;};
    });
in [
  # --- AI Assistant (Google Antigravity only; Copilot is disabled) ---
  (pickMp "google" "google-antigravity")

  # --- Modal Editing & Which-Key Leader Menu ---
  (pickMp "vscodevim" "vim")
  (pickMp "vspacecode" "whichkey")

  # --- Python & Jupyter Stack (`ms-toolsai.jupyter-keymap` intentionally omitted) ---
  (pickMp "ms-python" "python")
  # Ensure Pylance's native `pylance-service` binary is executable and NixOS-linked.
  (patchExt (pickMp "ms-python" "vscode-pylance") ''
    bin="$extDir/dist/bundled/bin/linux-x64/pylance-service"
    if [ -f "$bin" ]; then
      chmod +x "$bin"
      patchelf --set-interpreter "${dynLinker}" --add-rpath "${cppRpath}" "$bin"
    fi
  '')
  # Ensure debugpy's native attach library resolves `libstdc++.so.6` via RPATH.
  (patchExt (pickMp "ms-python" "debugpy") ''
    so="$extDir/bundled/libs/debugpy/_vendored/pydevd/pydevd_attach_to_process/attach_linux_amd64.so"
    if [ -f "$so" ]; then
      patchelf --add-rpath "${cppRpath}" "$so"
    fi
  '')
  (pickMp "charliermarsh" "ruff")
  # Use `linux-x64` marketplace VSIX (nixpkgs's universal build omits `linux-x64` zeromq),
  # patch `libstdc++.so.6` RPATH onto `zeromq` `.node` addons for Electron `dlopen()`,
  # and expose a writable `temp -> /tmp` symlink inside the read-only Nix store dir.
  (patchExt (pickMp "ms-toolsai" "jupyter") ''
    for so in "$extDir"/dist/node_modules/zeromq*/prebuilds/linux-x64/node.napi.glibc.node; do
      if [ -f "$so" ]; then
        patchelf --add-rpath "${cppRpath}" "$so"
      fi
    done
    ln -sfn /tmp "$extDir/temp"
  '')
  (pickMp "ms-toolsai" "jupyter-renderers")
  (pickMp "ms-toolsai" "vscode-jupyter-cell-tags")
  (pickMp "ms-toolsai" "vscode-jupyter-slideshow")

  # --- Data Science & Markdown ---
  # Make Data Wrangler's .NET 8 PROSE RPC host executable and patch RPATHs on it and
  # its bundled native ML libraries (`lib_lightgbm`, `libLdaNative`, `libFastTreeNative`).
  (patchExt (pickMp "ms-toolsai" "datawrangler") ''
    rpc="$extDir/out/RpcClient/Release/net8.0/DataWrangler.PROSE.RpcClient"
    if [ -f "$rpc" ]; then
      chmod +x "$rpc"
      patchelf --set-interpreter "${dynLinker}" --add-rpath "${dotnetRpath}" "$rpc"
    fi
    for so in "$extDir"/out/RpcClient/Release/net8.0/runtimes/linux-x64/native/*.so; do
      if [ -f "$so" ]; then
        patchelf --add-rpath "${cppRpath}" "$so"
      fi
    done
  '')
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
