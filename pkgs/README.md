# Upstream-Tracked Packages (`pkgs/by-name/`)

Self-contained packages placed at `pkgs/by-name/<name>/package.nix` are automatically:

1. **Exposed as flake packages** (`nix build .#<name>`) via [pkgs/lib.nix](lib.nix) and [pkgs/default.nix](default.nix) (direct/unguarded so `nix build` and `nix-update` always target the local recipe).
2. **Applied to `nixpkgs`** via [overlays/default.nix](../overlays/default.nix):
   - Auto-injects `prev.<name>` whenever `<name>` exists in `nixpkgs` and is listed in the function arguments (no custom `prev` argument, zero infinite recursion, and 100% compatible with plain `pkgs.callPackage`).
   - Enforces a `lib.versionOlder` **no-downgrade guard**: once `nixpkgs` ships an equal or newer version, NixOS hosts automatically use `prev.<name>` and hit `cache.nixos.org` (opt-in `forceOverride = true` overrides equal versions only, never downgrading).
3. **Validated in CI** by `checks.x86_64-linux.contract-upstream-packages` and `nix-lint` (`alejandra` + `deadnix`).
4. **Updated and safely retired weekly** by [`.github/workflows/upstream-packages-update.yml`](../.github/workflows/upstream-packages-update.yml) via `nix run .#update-upstream-packages -- --prune-retired`.

---

## Lifecycle Policies (`passthru.upstream`)

Add an optional `passthru.upstream` block only when overriding defaults:

| Field | Default | Values & Behavior |
| :--- | :--- | :--- |
| `policy` | `"bridge"` if in `nixpkgs`, else `"standalone"` | `"bridge"` (temporary lag-bridge; flagged retirable and auto-removed by `--prune-retired` once `nixpkgs >= local`), `"track"` (continuous weekly upstream tracking, e.g. browsers; still uses `cache.nixos.org` whenever `nixpkgs >= local`), `"standalone"` (package absent from `nixpkgs`). |
| `forceOverride` | `false` | Set `true` to keep a local patch-only override when `local.version == nixpkgs.version` (strict downgrades are still blocked). |
| `updater.type` | `"nix-update"` | `"nix-update"` (GitHub/GitLab/Codeberg/PyPI/crates.io/npm + Rust/Go/Node dep hashes), `"url-text"` (plain-text/regex HTTP version endpoint -> `nix-update --version`), `"http-redirect"` (HTTP 3xx `Location` header + `regex` -> `nix-update --version`), `"update-script"` (local `passthru.updateScript`), or `"manual"` (skip automated bumps). |
| `updater.extraArgs` | `[]` | Extra flags passed to `nix-update` (e.g., `["--version=branch"]` or `["--url=https://github.com/org/repo"]`). |

---

## Adding or Removing a Package

- **Add**: Create `pkgs/by-name/<name>/package.nix`, `git add` it, and run `nix run .#update-upstream-packages -- <name>` to populate hashes and build-verify. Zero edits to `flake.nix`, `overlays/`, `scripts/`, or CI are needed.
- **Remove / Retire**: `git rm -r pkgs/by-name/<name>` (or let `--prune-retired` remove `"bridge"` overrides automatically once `nixpkgs` catches up).

### 1. Prebuilt Binary / C / Python Override (`bridge` default)

```nix
{
  foo,
  fetchurl,
}:
foo.overrideAttrs (finalAttrs: _: {
  version = "1.0.0";
  src = fetchurl {
    url = "https://github.com/org/foo/releases/download/v${finalAttrs.version}/foo_${finalAttrs.version}_amd64.deb";
    hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  };
})
```

### 2. Custom HTTP Version Feed (`track` example, e.g. Brave)

```nix
{
  brave,
  fetchurl,
}:
brave.overrideAttrs (finalAttrs: old: {
  version = "1.100.62";
  src = fetchurl {
    url = "https://github.com/brave/brave-browser/releases/download/v${finalAttrs.version}/brave-browser_${finalAttrs.version}_amd64.deb";
    hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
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
```

### 3. Rust (`buildRustPackage`) Override

`buildRustPackage` constructs `cargoDeps` via `fetchCargoVendor` at call time, so override `cargoDeps` directly (`nix-update` updates `cargoDeps.vendorStaging` automatically):

```nix
{
  foo,
  fetchFromGitHub,
  rustPlatform,
}:
foo.overrideAttrs (finalAttrs: _: {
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
})
```

### 4. Go (`buildGoModule`) Override

Modern `buildGoModule` uses `finalAttrs`, so overriding `vendorHash` updates `goModules` cleanly (`nix-update` prefetches `goModules` automatically). If a specific upstream package diverges significantly or sets `vendorHash = null`, prefer a standalone `buildGoModule` derivation in `package.nix`.

```nix
{
  foo,
  fetchFromGitHub,
}:
foo.overrideAttrs (finalAttrs: _: {
  version = "1.0.0";
  src = fetchFromGitHub {
    owner = "org";
    repo = "foo";
    tag = "v${finalAttrs.version}";
    hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  };
  vendorHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
})
```

### 5. Node (`buildNpmPackage`) Override

```nix
{
  foo,
  fetchFromGitHub,
  fetchNpmDeps,
}:
foo.overrideAttrs (finalAttrs: _: {
  version = "1.0.0";
  src = fetchFromGitHub {
    owner = "org";
    repo = "foo";
    tag = "v${finalAttrs.version}";
    hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  };
  npmDeps = fetchNpmDeps {
    inherit (finalAttrs) pname version src;
    hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  };
})
```

### 6. Standalone Package (Absent from `nixpkgs`, or Full Recipe)

Use a normal `nixpkgs` `pkgs/by-name` recipe (`stdenv.mkDerivation`, `rustPlatform.buildRustPackage`, `buildGoModule`, etc.). Packages not in `nixpkgs` default to `policy = "standalone"` automatically.

---

## CLI Commands

```bash
# Offline status table (Local vs Nixpkgs, Effective source, Retirable bridges)
nix run .#update-upstream-packages -- --status

# Dry-run check of declarative HTTP feeds & retirable bridges (no file writes)
nix run .#update-upstream-packages -- --check

# Update all packages and batch-build verify
nix run .#update-upstream-packages

# Update and auto-remove retired `bridge` overrides (`nixpkgs >= local`)
nix run .#update-upstream-packages -- --prune-retired

# Update specific package(s) only
nix run .#update-upstream-packages -- brave brave-origin
```

For CI caching and optional private binary cache setup (`Mic92/hestia@v3`, `niks3` + R2, or FlakeHub Cache), see [`docs/Instructions.md`](../docs/Instructions.md#11-github-actions-automation--upstream-packages-pkgs).
