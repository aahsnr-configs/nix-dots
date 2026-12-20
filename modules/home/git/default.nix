# Multi-account Git + SSH signing setup ported declaratively from git-setup v7.0.0.
# Private keys (~/.ssh/id_ed25519_aahsnr_<account>) are managed by agenix
# (modules/system/secrets/default.nix). Public keys are non-secret: paste each
# `.pub` line into `accounts` below to also generate ~/.ssh/*.pub and
# ~/.config/git/allowed_signers declaratively.
{
  config,
  lib,
  pkgs,
  osConfig ? null,
  ...
}: let
  homeDir = config.home.homeDirectory;
  sshDir = "${homeDir}/.ssh";
  allowedSignersPath = "${config.xdg.configHome}/git/allowed_signers";
  # Only require agenix SSH keys and SSH commit signing once nixDots.secrets.enable = true.
  secretsEnabled = osConfig != null && (osConfig.nixDots.secrets.enable or false);

  # Exact account list from git-setup v7.0.0 (first entry is the global default).
  accounts = [
    {
      name = "configs";
      gitUser = "aahsnr-configs";
      email = "ahsanur041@proton.me";
      publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFS3zQW4AxRMjGXdG8yXtl9oP4ntvyqmqAXel5270/Lw ahsanur041@proton.me";
    }
    {
      name = "personal";
      gitUser = "aahsnr-personal";
      email = "ahsanur041@gmail.com";
      publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICbDuP30i791oF7KP9IHgD5/0NsMr2dJ9e5Q8PJf8N4Y ahsanur041@gmail.com";
    }
    {
      name = "work";
      gitUser = "aahsnr-work";
      email = "aahsnr@duck.com";
      publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFJN+lw8UKUaao5EoDUlbkrvvwSaJoLjrWQNnVt2DW5K aahsnr@duck.com";
    }
    {
      name = "common";
      gitUser = "aahsnr-common";
      email = "ahsan.05rahman@gmail.com";
      publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDMjSoV91F0ib/KKLus7bvpeH2OChbU0EvFzx3pVNlV3 ahsan.05rahman@gmail.com";
    }
    {
      name = "halcyon";
      gitUser = "halcyon-linux";
      email = "aahsnr041@proton.me";
      publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICSzfyKmyY0fSMCxR6FtsNqoiX9jddgFfrl6wpp8OSXG aahsnr041@proton.me";
    }
  ];

  defaultAccount = builtins.head accounts;
  defaultSigningEnabled = secretsEnabled && defaultAccount.publicKey != "";
  sshKeyPath = name: "${sshDir}/id_ed25519_aahsnr_${name}";
  sshCommandFor = name: "ssh -i ${sshKeyPath name} -o IdentitiesOnly=yes -o AddKeysToAgent=yes";

  accountsWithPubKeys = builtins.filter (acc: acc.publicKey != "") accounts;

  pubKeyFiles = builtins.listToAttrs (map (acc: {
      name = ".ssh/id_ed25519_aahsnr_${acc.name}.pub";
      value.text = "${acc.publicKey}\n";
    })
    accountsWithPubKeys);

  allowedSignersLines =
    map (acc: let
      parts = lib.splitString " " (lib.trim acc.publicKey);
      keyType = builtins.elemAt parts 0;
      keyBlob = builtins.elemAt parts 1;
    in ''${acc.email} namespaces="git" ${keyType} ${keyBlob}'')
    accountsWithPubKeys;
in {
  # Ensure ~/Git/<account> workspace directories and ~/.ssh/config.d exist.
  systemd.user.tmpfiles.rules =
    [
      "d %h/Git 0755 - - -"
      "d %h/.ssh 0700 - - -"
      "d %h/.ssh/config.d 0700 - - -"
    ]
    ++ map (acc: "d %h/Git/${acc.name} 0755 - - -") accounts;

  home.file = pubKeyFiles;

  xdg.configFile = lib.mkIf (accountsWithPubKeys != []) {
    "git/allowed_signers".text = "${lib.concatStringsSep "\n" allowedSignersLines}\n";
  };

  programs = {
    ssh = {
      enable = true;
      enableDefaultConfig = false;
      includes = ["config.d/*"];
    };

    git = {
      enable = true;
      package = pkgs.gitFull;
      settings =
        {
          user =
            {
              name = defaultAccount.gitUser;
              inherit (defaultAccount) email;
            }
            // lib.optionalAttrs defaultSigningEnabled {
              signingkey = "${sshKeyPath defaultAccount.name}.pub";
            };

          # General Git defaults from git-setup v7.0.0
          init.defaultBranch = "main";
          pull.rebase = false;
          push = {
            default = "current";
            autoSetupRemote = true;
          };
          fetch.prune = true;
          diff.colorMoved = "zebra";
          merge.conflictstyle = "diff3";
          rerere.enabled = true;
          core.autocrlf = "input";
        }
        // lib.optionalAttrs defaultSigningEnabled {
          gpg = {
            format = "ssh";
            ssh.allowedSignersFile = allowedSignersPath;
          };
          commit.gpgsign = true;
          tag.gpgsign = true;
        };

      # Conditional per-directory identity (plus SSH key and commit signing once secrets are enabled).
      includes =
        map (acc: let
          accSigningEnabled = secretsEnabled && acc.publicKey != "";
        in {
          condition = "gitdir:~/Git/${acc.name}/";
          contents =
            {
              user =
                {
                  name = acc.gitUser;
                  inherit (acc) email;
                }
                // lib.optionalAttrs accSigningEnabled {
                  signingkey = "${sshKeyPath acc.name}.pub";
                };
            }
            // lib.optionalAttrs secretsEnabled {
              core.sshCommand = sshCommandFor acc.name;
            }
            // lib.optionalAttrs accSigningEnabled {
              gpg = {
                format = "ssh";
                ssh.allowedSignersFile = allowedSignersPath;
              };
              commit.gpgsign = true;
              tag.gpgsign = true;
            };
        })
        accounts;
    };

    # GitHub CLI (gh) Configuration
    gh = {
      enable = true;
      settings = {
        git_protocol = "ssh";
        editor = "nvim";
        aliases = {
          "auth-configs" = "auth switch --hostname github.com --user aahsnr-configs";
          "auth-personal" = "auth switch --hostname github.com --user aahsnr-personal";
          "auth-work" = "auth switch --hostname github.com --user aahsnr-work";
          "auth-common" = "auth switch --hostname github.com --user aahsnr-common";
          "auth-halcyon" = "auth switch --hostname github.com --user halcyon-linux";
        };
      };
    };
  };
}
