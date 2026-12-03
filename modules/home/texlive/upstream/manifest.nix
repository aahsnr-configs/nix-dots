# Declarative upstream TeX Live package manifest.
#
# - `baseScheme`: Nixpkgs TeX Live scheme providing compiled C/C++ engines and
#   fallback packages (`scheme-full` for maximum compatibility).
# - `skipUpstream`: engine-coupled / compiled binary packages intentionally kept
#   from Nixpkgs so shared libraries, Python helpers (`latexminted`), and
#   `fmtutil` stay ABI/version-compatible on NixOS.
# - `scriptPackages`: upstream packages whose CLI scripts are explicitly
#   installed and wrapped in `overrides.nix`. Any other package with `binfiles`
#   in `texlive.tlpdb` is automatically skipped by `update.py` so CLI binaries
#   from Nixpkgs are never silently shadowed.
# - `packages`: upstream CTAN `tlnet` packages (and optional collections) built
#   as pure /nix/store derivations from `lock.json` that override Nixpkgs's
#   older TeX Live snapshot via `pkgs.texlive.withPackages`.
# - `customSources`: optional non-CTAN / GitHub-only LaTeX packages fetched
#   directly from GitHub and installed into `$tex/tex/latex/<name>/`.
{
  baseScheme = "scheme-full";

  skipUpstream = [
    "texlive.infra"
    "kpathsea"
    "tetex"
    "pdftex"
    "xetex"
    "luatex"
    "luahbtex"
    "metapost"
    "dvisvgm"
    "dvipng"
    "biber"
    "biber-ms"
    "latex-bin"
    "latex-base"
    "l3kernel"
    "l3backend"
    "l3packages"
    "asymptote"
    "tex"
    "etex"
    "mptopdf"
    # Keep minted version-locked with Nixpkgs's Python `latexminted` helper.
    "minted"
  ];

  scriptPackages = [
    "epstopdf"
    "glossaries"
    "latexmk"
  ];

  packages = [
    # Core scientific & Org-mode authoring stack
    "amsmath"
    "mathtools"
    "physics"
    "siunitx"
    "booktabs"
    "hyperref"
    "cleveref"
    "wrapfig"
    "ulem"
    "capt-of"
    "latexmk"

    # Layout, typography & Unicode fonts
    "geometry"
    "fancyhdr"
    "enumitem"
    "microtype"
    "fontspec"
    "unicode-math"
    "xcolor"
    "caption"
    "setspace"
    "titlesec"

    # Graphics, boxes, code & algorithms
    "pgf"
    "tcolorbox"
    "listings"
    "algorithm2e"
    "beamer"

    # Bibliography & references
    "biblatex"
    "csquotes"
    "glossaries"
    "mhchem"
    "aidisclose"
    "ktbox"
  ];

  # Example customSources entry:
  # customSources = {
  #   my-pkg = {
  #     fetcher = "github";
  #     owner = "author";
  #     repo = "my-pkg";
  #     subdir = ".";
  #   };
  # };
  customSources = {};
}
