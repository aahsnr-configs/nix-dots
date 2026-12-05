# Pillar 5 (Topology B): Packages the ephemeral Hetzner Cloud burst builder as `apps.x86_64-linux.hetzner-burst`.
{pkgs}: let
  drv = pkgs.writeShellApplication {
    name = "hetzner-burst";
    runtimeInputs = with pkgs; [
      coreutils
      hcloud
      nix
      openssh
    ];
    text = builtins.readFile ./burst-build.sh;
  };
in {
  hetzner-burst = {
    type = "app";
    program = "${drv}/bin/hetzner-burst";
    meta.description = "Provision an ephemeral Hetzner Cloud builder for heavy full-closure builds";
  };
}
