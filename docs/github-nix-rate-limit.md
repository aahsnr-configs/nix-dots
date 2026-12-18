# Avoiding GitHub 403 Rate-Limit Errors in Nix

Unauthenticated requests to the GitHub REST API are limited to 60 requests per hour per IP address. On shared networks or CGNAT this limit runs out quickly during flake evaluation and updates. Authenticating Nix's GitHub fetches with a zero-scope personal access token raises the limit to 5,000 requests per hour per account.

Do not commit a plaintext token anywhere in this repository; GitHub secret scanning revokes exposed tokens automatically.

## 1. Create a non-expiring, zero-scope GitHub PAT

Create the token on one GitHub account (for example `aahsnr-configs`). Any single account works for public flake inputs.

1. Open https://github.com/settings/tokens/new (Personal access tokens, classic).
2. Set **Note** to something recognizable like `nix-rate-limit`.
3. Set **Expiration** to **No expiration**.
4. Leave every scope checkbox unchecked.
5. Click **Generate token** and copy the `ghp_...` value into your password manager.

With no scopes selected, the token only has read-only access to public data and raises the API rate limit. It cannot read private repositories, push code, or modify account settings.

Note: GitHub automatically revokes any personal access token that goes unused for one full year. Regular rebuilds and the nightly `nixos-upgrade` timer keep the token active so it does not hit that inactivity cutoff.

## 2. Store it permanently in `nix-dots` with `agenix`

`modules/system/secrets/default.nix` already wires `secrets/nix-access-tokens.age` into `/etc/nix/nix.conf` via `!include /run/agenix/nix-access-tokens` (owned by `ahsan:users`, mode `0400`, so both `nix-daemon` and `ahsan` can read it).

### Option A: During first boot (`post-install-setup`)

Run `post-install-setup` and paste the `ghp_...` token when prompted for `nix-access-tokens`. The script writes `access-tokens = github.com=<PAT>` into `secrets/nix-access-tokens.age`, enables `nixDots.secrets.nixAccessTokens.enable = true;` in `hosts/<host>/configuration.nix`, rebuilds, and commits the encrypted `.age` file.

### Option B: Manually after `agenix` is set up

1. Encrypt the token file from the repository root:

   ```bash
   agenix -e secrets/nix-access-tokens.age
   ```

   Enter a single line:

   ```text
   access-tokens = github.com=<YOUR_PAT>
   ```

2. Enable the module option in `hosts/aevora/configuration.nix` and `hosts/zephyrus/configuration.nix`:

   ```nix
   nixDots.secrets.nixAccessTokens.enable = true;
   ```

3. Commit `secrets/nix-access-tokens.age` and the host config file(s), then rebuild:

   ```bash
   nixos-rebuild switch --sudo --flake .#<host>
   ```

### Optional: Non-NixOS machine

If you also run `nix` on a non-NixOS workstation, place the same line in your user Nix config:

```bash
install -d -m 0700 ~/.config/nix
printf 'access-tokens = github.com=<YOUR_PAT>\n' >> ~/.config/nix/nix.conf
chmod 600 ~/.config/nix/nix.conf
```

## 3. Isolation from SSH, GnuPG, and multi-account Git

Configuring this token in `nix.conf` does not affect your SSH keys, GnuPG keys, Git identities, or `gh` CLI authentication:

- **GitHub account side:** Personal access tokens (`Developer settings -> Personal access tokens`), SSH authentication/signing keys, and GPG keys (`Settings -> SSH and GPG keys`) are independent credentials on GitHub. Creating or revoking a zero-scope PAT does not alter or disable any SSH or GPG key.
- **Local tool isolation:** `nix.conf` (`access-tokens = github.com=...`) is read only by `nix` and `nix-daemon` for HTTP fetches of `github:` flake inputs and tarballs. It does not touch `~/.ssh/`, `ssh-agent`, `~/.gnupg/`, `gpg-agent`, `~/.gitconfig`, Git credential helpers, or `~/.config/gh/hosts.yml`.
- **Multi-account Git (`modules/home/git/default.nix`):** Directory-scoped `core.sshCommand`, `IdentitiesOnly=yes`, commit signing (`gpg.format = "ssh"` or external GnuPG signing), and `gh` SSH protocol / account-switching aliases continue to work unchanged across all five GitHub accounts.

To keep that isolation intact, avoid doing the following with this token:

- Do not export `GH_TOKEN` or `GITHUB_TOKEN` in your shell environment. The `gh` CLI gives those variables precedence over stored credentials, which overrides multi-account switching (`gh auth-configs`, `gh auth-personal`, etc.).
- Do not add the PAT to `~/.git-credentials`, a Git credential helper, or `~/.netrc`.
- Keep repository remotes on SSH (`git@github.com:...`) instead of HTTPS.

## 4. Verify

```bash
nix config show access-tokens
curl -sH "Authorization: token <YOUR_PAT>" https://api.github.com/rate_limit | grep -A3 '"core"'
```

`nix config show access-tokens` should print `github.com=<YOUR_PAT>`, and the GitHub API response should report `"limit": 5000`.
