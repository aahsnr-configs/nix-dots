# uv fast Python package & project manager.
# Uses NixOS's system Python (`only-system`, never downloads unmanaged prebuilt Python binaries)
# while `programs.nix-ld` handles C-extension wheels smoothly.
{
  config,
  lib,
  ...
}: {
  programs.uv = {
    enable = true;
    settings = {
      python-downloads = "never";
      python-preference = "only-system";
    };
  };

  programs.zsh.initContent = lib.mkIf config.programs.zsh.enable (
    lib.mkOrder 1000 ''
      if (( $+commands[uv] )); then
        eval "$(uv generate-shell-completion zsh)"
      fi
      if (( $+commands[uvx] )); then
        eval "$(uvx --generate-shell-completion zsh)"
      fi
    ''
  );
}
