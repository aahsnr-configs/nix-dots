# Single-list manifest of nixpkgs packages to keep ahead of nixpkgs-unstable.
#
# To track a package, add its nixpkgs attribute name (or dotted path like
# "python3Packages.httpx") to `packages`, commit and push (or run
# `nix run .#update-upstream-packages`), and `pkgs/lock.json` is maintained
# automatically with Nix-verified hashes.
#
# - `nixpkgs` always wins (hitting cache.nixos.org) whenever nixpkgs >= lock.
# - When nixpkgs catches up, the updater removes the package's entry from
#   `pkgs/lock.json` while keeping its name here so future releases are picked
#   up automatically.
# - Add an entry under `hints` ONLY when upstream cannot be inferred from
#   nixpkgs's `src` alone (e.g., Brave mixes Android/beta/origin tags in one repo).
{
  packages = [
    "brave"
    "brave-origin"
    "vscode"
  ];

  # Optional per-package hints for non-standard release feeds.
  # Allowed keys per package:
  #   versionUrl, redirectUrl, regex, stripPrefix, url, tagPrefix, srcUrl, versionRegex
  hints = {
    brave.versionUrl = "https://versions.brave.com/latest/release-linux-x64.version";
    brave-origin.versionUrl = "https://versions.brave.com/latest/origin-release-linux-x64.version";
    vscode = {
      versionUrl = "https://update.code.visualstudio.com/api/update/linux-x64/stable/latest";
      regex = ''"productVersion"\s*:\s*"([0-9]+\.[0-9]+\.[0-9]+)"'';
    };
  };
}
