# Upstream-Tracked Packages (`pkgs/`)

Packages placed in `pkgs/<name>/default.nix` are automatically:
1. Exposed as flake packages (`nix build .#<name>`).
2. Applied to `nixpkgs` via `overlays/default.nix` with a `lib.versionOlder` no-downgrade guard (once `nixpkgs-unstable` catches up to or surpasses the override version, `nix-dots` automatically uses `prev.<name>` and `cache.nixos.org`).
3. Updated weekly by `.github/workflows/upstream-packages-update.yml` (via `nix run .#update-upstream-packages`), build-verified, optionally pushed to Cachix, and auto-merged to `master` so `system.autoUpgrade` installs them at `04:00`.

## Adding a Package

Create `pkgs/<name>/default.nix` and `git add` it. No edits to `flake.nix`, `overlays/`, or CI are needed.

### 1. Simple Override (Prebuilt / C / Python / Script)
```nix
{
  fetchurl,
  prev,
}: let
  version = "1.0.0";
in
  prev.foo.overrideAttrs (old: {
    inherit version;
    src = fetchurl {
      url = "https://github.com/org/foo/releases/download/v${version}/foo_${version}_amd64.deb";
      hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
    };
    passthru = (old.passthru or {}) // {updateScript = null;};
  })
```

### 2. Rust (`buildRustPackage`) Override
```nix
{
  fetchFromGitHub,
  rustPlatform,
  prev,
}:
prev.foo.overrideAttrs (finalAttrs: old: {
  version = "1.0.0";
  src = fetchFromGitHub {
    owner = "org";
    repo = "foo";
    tag = "v${finalAttrs.version}";
    hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  };
  cargoDeps = rustPlatform.fetchCargoVendor {
    inherit (finalAttrs) pname version src;
    hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  };
  passthru = (old.passthru or {}) // {updateScript = null;};
})
```

### 3. Go (`buildGoModule`) Override
```nix
{
  fetchFromGitHub,
  prev,
}: let
  version = "1.0.0";
  src = fetchFromGitHub {
    owner = "org";
    repo = "foo";
    tag = "v${version}";
    hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  };
in
  (prev.foo.overrideAttrs (old: {
    inherit version src;
    vendorHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
    passthru = (old.passthru or {}) // {updateScript = null;};
  })).overrideAttrs (old: {
    goModules = old.goModules.overrideAttrs {
      inherit src;
      outputHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
    };
  })
```

### 4. Running Updates Manually
```bash
# Update all tracked packages
nix run .#update-upstream-packages

# Update specific package(s)
nix run .#update-upstream-packages -- brave brave-origin
```

## Enabling Cachix Binary Cache (One-Time Setup)

1. Create a free cache at `https://app.cachix.org` (e.g., `aahsnr-nix-dots`).
2. In GitHub repo **Settings → Secrets and variables → Actions**:
   - Add Secret `CACHIX_AUTH_TOKEN` (Write token from Cachix).
   - Add Variable `CACHIX_CACHE_NAME` (your cache name).
3. Add `https://<your-cache>.cachix.org` and its public key to `nix.settings.substituters` and `nix.settings.trusted-public-keys` in `modules/system/nix/default.nix`.
