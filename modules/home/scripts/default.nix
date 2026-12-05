{pkgs, ...}: let
  # Package the multi-account Git + SSH setup Bash script with pinned runtime tools.
  # `writeShellApplication` automatically runs `bash -n` and `shellcheck` in checkPhase.
  gitSetup = pkgs.writeShellApplication {
    name = "git-setup";
    runtimeInputs = [
      pkgs.git
      pkgs.openssh
      pkgs.gawk
      pkgs.diffutils
      pkgs.coreutils
      pkgs.gnugrep
      pkgs.gh
    ];
    text = builtins.readFile ./bin/git-setup;
  };
in {
  home.packages = [gitSetup];
}
