# Declarative TeX Live module using Home Manager's native `programs.texlive`
# (disable per-host via `programs.texlive.enable = lib.mkForce false`).
# Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.texlive;
  upstream = import ./upstream/builder.nix {inherit lib pkgs;};

  isUpstreamDelegatedToNixpkgs = name:
    builtins.elem name upstream.skipUpstream
    || builtins.elem name upstream.nixpkgsFallback;

  unlockedExtraPackages =
    lib.filter (
      name: !(upstream.isLocked name) && !(isUpstreamDelegatedToNixpkgs name)
    )
    (lib.unique cfg.extraPackages);

  delegatedFromExtra = lib.filter isUpstreamDelegatedToNixpkgs (lib.unique cfg.extraPackages);

  allNixpkgsPackages = lib.unique (
    upstream.nixpkgsPackages
    ++ delegatedFromExtra
    ++ cfg.nixpkgsExtraPackages
  );
  missingNixpkgsPackages = lib.filter (name: !(pkgs.texlive ? ${name})) allNixpkgsPackages;
in {
  options.nixDots.texlive = {
    scheme = lib.mkOption {
      type = lib.types.str;
      default = upstream.baseScheme;
      example = "scheme-full";
      description = "Base Nixpkgs TeX Live scheme (e.g. `scheme-basic`, `scheme-small`, `scheme-medium`, `scheme-full`).";
    };

    extraPackages = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [];
      example = ["tikz-cd" "forest"];
      description = ''
        Additional individual TeX Live packages (or CTAN collections) pulled from
        upstream CTAN `tlnet` via `lock.json`. After adding packages here, run
        `nix run .#update-texlive-packages` to fetch and pin their hashes.
      '';
    };

    nixpkgsExtraPackages = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [];
      example = ["biber" "biblatex"];
      description = "Additional individual Nixpkgs TeX Live package or collection names (bypassing upstream CTAN `lock.json`).";
    };
  };

  config = {
    assertions = lib.optionals config.programs.texlive.enable [
      {
        assertion = pkgs.texlive ? ${cfg.scheme};
        message = "nixDots.texlive.scheme: unknown pkgs.texlive scheme '${cfg.scheme}'.";
      }
      {
        assertion = unlockedExtraPackages == [];
        message = ''
          nixDots.texlive.extraPackages: package(s) not yet locked in modules/home/texlive/upstream/lock.json: ${lib.concatStringsSep ", " unlockedExtraPackages}.
          Run `nix run .#update-texlive-packages` to fetch and lock them from upstream CTAN tlnet (or add to `nixDots.texlive.nixpkgsExtraPackages` for Nixpkgs TeX Live).
        '';
      }
      {
        assertion = missingNixpkgsPackages == [];
        message = "nixDots.texlive: unknown pkgs.texlive package(s): ${lib.concatStringsSep ", " missingNixpkgsPackages}";
      }
    ];

    programs.texlive = {
      enable = lib.mkDefault true;

      # Home Manager's `programs.texlive` evaluates `lib.attrValues (extraPackages ps)`
      # (sorted lexicographically by key) when calling `texlive.withPackages`.
      # Prefixing Nixpkgs base/extra keys with "~" (ASCII 0x7e) guarantees they
      # sort after every upstream CTAN package so upstream CTAN derivations win
      # `genericClosure` deduplication while Nixpkgs keeps compiled engines and
      # binary-coupled packages.
      extraPackages = lib.mkDefault (
        ps:
          upstream.selectFor ps cfg.extraPackages
          // {
            ${upstream.baseSchemeKey} = ps.${cfg.scheme};
          }
          // builtins.listToAttrs (
            map (name: {
              name = "~extra-${name}";
              value = ps.${name};
            })
            allNixpkgsPackages
          )
      );
    };

    home.packages = lib.mkIf config.programs.texlive.enable [
      pkgs.texlab
      pkgs.tectonic
      pkgs.ghostscript
      pkgs.imagemagick
    ];
  };
}
