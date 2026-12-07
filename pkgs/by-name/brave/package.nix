# Upstream-tracked Brave Browser override (auto-updated weekly by GitHub Actions).
# Run inside NixPak sandbox via `modules/home/nixpak/apps/browsers.nix`.
{
  brave,
  fetchurl,
}:
brave.overrideAttrs (finalAttrs: old: {
  version = "1.100.62";
  src = fetchurl {
    url = "https://github.com/brave/brave-browser/releases/download/v${finalAttrs.version}/brave-browser_${finalAttrs.version}_amd64.deb";
    hash = "sha256-4nkzEZy96h7/5VsDF3u4OQmkFKl3YUS9LdSi6MoTcVU=";
  };
  passthru =
    (old.passthru or {})
    // {
      upstream = {
        policy = "track";
        updater = {
          type = "url-text";
          url = "https://versions.brave.com/latest/release-linux-x64.version";
        };
      };
    };
})
