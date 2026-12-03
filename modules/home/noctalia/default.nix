# Home Manager entrypoint for Noctalia Shell v5 and Luciole.
# Note: ./greeter.nix is a NixOS display-manager module and is imported from
# modules/system/default.nix rather than Home Manager.
{...}: {
  imports = [
    ./shell.nix
    ./luciole.nix
  ];
}
