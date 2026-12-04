# Upstream-tracked Brave Origin (hardened stripped-down Brave variant) override.
# Run inside a strict pasta-isolated NixPak sandbox via `modules/home/nixpak/apps/browsers.nix`.
{
  fetchurl,
  prev,
  python3,
  writeShellScript,
}: let
  version = "1.100.59";
in
  prev.brave-origin.overrideAttrs (old: {
    inherit version;
    src = fetchurl {
      url = "https://github.com/brave/brave-browser/releases/download/v${version}/brave-origin_${version}_amd64.deb";
      hash = "sha256-zjilCvw0Sa6cMFEAYIxqurGjDIX3UZFRh718Y0src28=";
    };
    passthru =
      (old.passthru or {})
      // {
        updateScript = writeShellScript "update-brave-origin" ''
          exec ${python3}/bin/python3 ${../../scripts/update-brave.py} brave-origin
        '';
      };
  })
