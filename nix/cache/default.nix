# Closure intelligence app (`apps.x86_64-linux.closure-audit`).
{pkgs}: let
  drv = pkgs.writeShellApplication {
    name = "closure-audit";
    runtimeInputs = with pkgs; [python3 nix git];
    text = ''
      exec python3 ${./closure-audit.py} "$@"
    '';
  };
in {
  closure-audit = {
    type = "app";
    program = "${drv}/bin/closure-audit";
    meta.description = "Audit upstream cache misses, CachyOS kernel cache hits, and unfree license firewall";
  };
}
