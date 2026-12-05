# GitHub Repository & Workflow Setup (`nix-dots`)

Remaining manual steps to finish setting up [`aahsnr-configs/nix-dots`](https://github.com/aahsnr-configs/nix-dots) for [`.github/workflows/ci.yml`](../.github/workflows/ci.yml), [`.github/workflows/hestia-gc.yml`](../.github/workflows/hestia-gc.yml), [`.github/workflows/flake-update.yml`](../.github/workflows/flake-update.yml), [`.github/workflows/upstream-packages-update.yml`](../.github/workflows/upstream-packages-update.yml), and [`.github/workflows/emacs-packages-update.yml`](../.github/workflows/emacs-packages-update.yml).

> **Related docs:**
> - [`docs/Instructions.md`](Instructions.md) — Main repository, CI, secrets, and operations handbook.
> - [`docs/EXTENDED_VERIFICATION.md`](EXTENDED_VERIFICATION.md) — Extended verification guide (`sudo`, online cache, CI, Hetzner burst, and target hardware).

---

## Remaining Manual Steps (Your Action Needed)

### 1. Create & Add `AUTO_MERGE_TOKEN` Secret *(Recommended)*

Without this token, weekly update PRs fall back to `GITHUB_TOKEN`. GitHub suppresses recursive `on: pull_request` workflows triggered by `GITHUB_TOKEN`, so **no CI checks will start at all** until you manually **close and reopen** the PR (or push a new commit).

1. Go to **GitHub Profile → Settings → Developer settings → Personal access tokens → Fine-grained tokens → Generate new token**:
   - **Token name:** `nix-dots-auto-merge`
   - **Resource owner:** `aahsnr-configs`
   - **Expiration:** Pick a long expiration (e.g., `Custom` / `366 days` or `No expiration` if permitted; set a rotation reminder if using a finite expiry)
   - **Repository access:** Select **`Only select repositories`** → click **`Select repositories`** → choose **`aahsnr-configs/nix-dots`**
   - **Permissions:**
     1. Ensure the **`Repositories`** tab is selected (not `Account`).
     2. Click **`+ Add permissions`** (top-right of the Permissions box).
     3. Select **`Contents`** and **`Pull requests`** from the dropdown list.
     4. For each added permission row, set the access level dropdown to **`Read and write`** *(GitHub automatically adds mandatory `Metadata: Read-only`)*.
   - Click **`Generate token`** and copy the generated token immediately (shown only once).
2. Save the token as a repository secret in **`aahsnr-configs/nix-dots` → Settings → Secrets and variables → Actions → Secrets tab → New repository secret**:
   - **Name:** `AUTO_MERGE_TOKEN`
   - **Secret:** *(paste your fine-grained PAT)*
   - Click **`Add secret`**.
   - *(Or set it directly from your own terminal without exposing it to chat: `gh secret set AUTO_MERGE_TOKEN --repo aahsnr-configs/nix-dots`)*

### 2. Optional: Private Binary Cache Secrets & Variables

Only needed if you want Stage 4 (`closure-build-and-cache` in [`.github/workflows/ci.yml`](../.github/workflows/ci.yml)) to push full private `aevora` & `zephyrus` closures after `master` builds:

- **Self-hosted `niks3` + Cloudflare R2 / S3 — GitHub OIDC via `Mic92/niks3-action@v1` *(recommended, zero static secrets)*:**
  - **Variables (`Settings → Secrets and variables → Actions → Variables`):**
    - `NIKS3_SERVER_URL` (e.g. `https://cache.example.com`)
    - `NIKS3_AUTH_MODE` = `oidc`
  - Configure your `niks3` server with `services.niks3.oidc.providers.github` (`issuer = "https://token.actions.githubusercontent.com"`, `audience = "https://cache.example.com"`, `boundClaims.repository = [ "aahsnr-configs/nix-dots" ]`).
- **Self-hosted `niks3` + Cloudflare R2 / S3 — Static API Token fallback:**
  - **Variable:** `NIKS3_SERVER_URL` (leave `NIKS3_AUTH_MODE` unset or non-`oidc`)
  - **Secret:** `NIKS3_AUTH_TOKEN` (`Settings → Secrets and variables → Actions → Secrets`; written at runtime to a `0600` temp file and passed via `--auth-token-path`)
- **Paid FlakeHub Cache (OIDC — no static secret needed):**
  - **Prerequisites:** Active FlakeHub Cache plan with `aahsnr-configs/nix-dots` enrolled/linked on [FlakeHub](https://flakehub.com).
  - **Variable (`Settings → Secrets and variables → Actions → Variables tab`):** `FLAKEHUB_CACHE_ENABLED` = `true`

### 3. Commit, Push & Run First Live Verification

Because **`master-ci-protection`** has **Repository Admin bypass** enabled, your initial push directly to `master` (e.g., via `~/Downloads/git-commit-groups.sh`) will succeed without needing a PR first. Once pushed:

1. **Test PR flow:** Open a PR against `master` and confirm:
   - `Zero-VM Gate (Contracts, Compilers & Labs)` passes.
   - `Zero-VM Loopback Disko + Btrfs Storage Lab` passes.
   - `PR Closure Telemetry Comment` posts the closure audit table on the PR (runs on same-repo PRs; safely skipped on fork PRs).
2. **Test Stage 4 full closure build:** Trigger manually from GitHub UI (**Actions → Zero-VM Verification & Closure CI → Run workflow**, `build_full_closures = true`, `fail_on_kernel_miss = true`) or via CLI:
   ```bash
   gh workflow run ci.yml --repo aahsnr-configs/nix-dots \
     -f build_full_closures=true \
     -f fail_on_kernel_miss=true
   ```
3. **Test weekly update workflows & Hestia GC:** Trigger `flake-update.yml`, `upstream-packages-update.yml`, `emacs-packages-update.yml`, and `hestia-gc.yml` (`dry-run=true`) once via `workflow_dispatch` to confirm automated PRs trigger `ci.yml` automatically and Hestia GC authenticates cleanly.

---

## Already Configured via `gh` CLI (Active on `aahsnr-configs/nix-dots`)

- **Pull Requests (`Settings → General → Pull Requests`):**
  - `allow_squash_merge = true`
  - `allow_auto_merge = true`
  - `delete_branch_on_merge = true`
- **Workflow Permissions (`Settings → Actions → General`):**
  - `default_workflow_permissions = "read"`
  - `can_approve_pull_request_reviews = true`
- **Branch Ruleset (`Settings → Rules → Rulesets`):**
  - Name: **`master-ci-protection`** (ID `28811880`, status: `active`, target: `refs/heads/master`, Repository Admin bypass enabled)
  - Rules: block deletion, block non-fast-forward force pushes, require PR (`required_approving_review_count = 0`, `require_extra_approval_for_unattributed_changes = false` so solo and automated PR auto-merge work cleanly), and require both status checks:
    - `Zero-VM Gate (Contracts, Compilers & Labs)`
    - `Zero-VM Loopback Disko + Btrfs Storage Lab`
- **Labels (`Issues → Labels`):**
  - `build-full`, `automated`, and `dependencies` created.
- **Automated GHA Cache Maintenance (`.github/workflows/hestia-gc.yml`):**
  - Scheduled daily at `01:30 UTC` (`07:30 Asia/Dhaka`) using `Mic92/hestia@v3` + `"$HESTIA_BIN" gc` (`actions: write`) to prune unused cache packs within GitHub's 10 GB repository quota.
