# Pillar 4 & 6: Packages closure intelligence, PR telemetry, offline seeding, and air-gapped proof apps.
{pkgs}: let
  mkPyApp = {
    name,
    description,
    script,
    runtimeInputs,
  }: let
    drv = pkgs.writeShellApplication {
      inherit name;
      runtimeInputs = [pkgs.python3] ++ runtimeInputs;
      text = ''
        exec python3 ${script} "$@"
      '';
    };
  in {
    type = "app";
    program = "${drv}/bin/${name}";
    meta.description = description;
  };

  mkShApp = {
    name,
    description,
    script,
    runtimeInputs,
  }: let
    drv = pkgs.writeShellApplication {
      inherit name runtimeInputs;
      text = builtins.readFile script;
    };
  in {
    type = "app";
    program = "${drv}/bin/${name}";
    meta.description = description;
  };
in {
  closure-audit = mkPyApp {
    name = "closure-audit";
    description = "Audit upstream cache misses, CachyOS kernel cache hits, and unfree license firewall";
    script = ./closure-audit.py;
    runtimeInputs = with pkgs; [nix git];
  };

  pr-telemetry = mkPyApp {
    name = "pr-telemetry";
    description = "Render PR closure diff, systemd hardening scores, and cache-miss Markdown summary";
    script = ./pr-telemetry.py;
    runtimeInputs = with pkgs; [nvd nix];
  };

  offline-seed = mkPyApp {
    name = "offline-seed";
    description = "Export self-contained offline flake + binary cache seed (install or dev-offline)";
    script = ./offline-seed.py;
    runtimeInputs = with pkgs; [nix git coreutils];
  };

  lab-offline-proof = mkShApp {
    name = "lab-offline-proof";
    description = "Prove zero-network air-gapped evaluation and build inside unshare -Urn";
    script = ./offline-proof.sh;
    runtimeInputs = with pkgs; [
      coreutils
      git
      gnugrep
      gnutar
      gawk
      iproute2
      nix
      util-linux
    ];
  };
}
