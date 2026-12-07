# Upstream-tracked Brave Origin (hardened stripped-down Brave variant) override.
# Run inside a strict pasta-isolated NixPak sandbox via `modules/home/nixpak/apps/browsers.nix`.
{
  brave-origin,
  fetchurl,
}:
brave-origin.overrideAttrs (finalAttrs: old: {
  version = "1.100.59";
  src = fetchurl {
    url = "https://github.com/brave/brave-browser/releases/download/v${finalAttrs.version}/brave-origin_${finalAttrs.version}_amd64.deb";
    hash = "sha256-zjilCvw0Sa6cMFEAYIxqurGjDIX3UZFRh718Y0src28=";
  };
  passthru =
    (old.passthru or {})
    // {
      upstream = {
        policy = "track";
        updater = {
          type = "url-text";
          url = "https://versions.brave.com/latest/origin-release-linux-x64.version";
        };
      };
    };
})
