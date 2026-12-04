# Upstream-tracked Brave Browser override (auto-updated weekly by GitHub Actions).
# Run inside NixPak sandbox via `modules/home/nixpak/apps/browsers.nix`.
{
  fetchurl,
  prev,
  python3,
  writeShellScript,
}: let
  version = "1.100.62";
in
  prev.brave.overrideAttrs (old: {
    inherit version;
    src = fetchurl {
      url = "https://github.com/brave/brave-browser/releases/download/v${version}/brave-browser_${version}_amd64.deb";
      hash = "sha256-4nkzEZy96h7/5VsDF3u4OQmkFKl3YUS9LdSi6MoTcVU=";
    };
    passthru =
      (old.passthru or {})
      // {
        updateScript = writeShellScript "update-brave" ''
          exec ${python3}/bin/python3 ${../../scripts/update-brave.py} brave
        '';
      };
  })
