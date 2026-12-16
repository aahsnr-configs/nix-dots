# Declarative upstream TeX Live package manifest.
#
# - `baseScheme`: Nixpkgs TeX Live scheme providing compiled C/C++ engines and
#   fallback packages (`scheme-medium` for a compact full-featured base).
# - `nixpkgsPackages`: additional Nixpkgs TeX Live packages (typically binary-
#   or helper-coupled packages in `skipUpstream` absent from `baseScheme`).
# - `skipUpstream`: engine-, kernel-, or binary-coupled packages kept on
#   Nixpkgs so shared libraries, compiled helpers (`biber`, `latexminted`),
#   `latex3/latex2e` required bundles, and `fmtutil` formats stay compatible.
# - `scriptPackages`: upstream packages whose CLI scripts are explicitly
#   installed and patched in `overrides.nix`. Any other package with `binfiles`
#   in `texlive.tlpdb` is automatically skipped by `update.py` (without pulling
#   its transitive dependencies) so Nixpkgs binaries stay version-matched.
# - `packages`: upstream CTAN `tlnet` packages (and optional collections) built
#   as pure /nix/store derivations from `lock.json` that override strictly older
#   Nixpkgs revisions via `programs.texlive`.
# - `customSources`: optional non-CTAN LaTeX packages fetched via `"github"` or
#   `"git"` (supporting optional `subdir`, `deps`, and `fetchSubmodules` for git;
#   TDS directories `tex/`, `fonts/`, `bibtex/`, `dvips/`, `metapost/`, `scripts/`
#   are copied intact; otherwise package files (`*.sty`, `*.cls`, etc.) up to
#   depth 2 (pruning docs/tests/examples/build/hidden dirs) and top-level
#   `*.tex` files under `subdir` are installed into `$tex/tex/latex/<name>/`).
{
  baseScheme = "scheme-medium";

  nixpkgsPackages = [
    "biber"
    "biblatex"
    "minted"
  ];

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
    # Keep biblatex strictly version-locked with Nixpkgs's compiled biber binary.
    "biber"
    "biber-ms"
    "biblatex"
    # Keep LaTeX2e kernel (packaged as `latex` in TeX Live, `latex-base` on CTAN)
    # and its lockstep required / PDF-management / tagging bundles aligned with
    # Nixpkgs's prebuilt `.fmt` dumps (e.g. tools' array.sty v2.7b requires
    # LaTeX2e 2026/06/01 on top of a frozen 2025-11-01 kernel).
    "latex"
    "latex-bin"
    "latexconfig"
    "latex-fonts"
    "l3kernel"
    "l3backend"
    "l3packages"
    "amsmath"
    "amscls"
    "graphics"
    "graphics-cfg"
    "graphics-def"
    "tools"
    "firstaid"
    "latex-lab"
    "cyrillic"
    "psnfss"
    "babel"
    "pdfmanagement"
    "pdfmanagement-testphase"
    "tagpdf"
    "asymptote"
    "tex"
    "etex"
    "mptopdf"
    # Keep minted version-locked with Nixpkgs's Python `latexminted` helper.
    "minted"
  ];

  scriptPackages = [
    # Pulled from baseScheme while `graphics` is skipped; kept here so any
    # direct or transitive `epstopdf` inclusion gets the patched bin container.
    "epstopdf"
    "glossaries"
    "latexmk"
  ];

  packages = [
    # Core scientific & Org-mode authoring stack (`amsmath` comes from baseScheme)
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

    # Bibliography & references (`biblatex` comes from baseScheme alongside `biber`)
    "csquotes"
    "glossaries"
    "mhchem"
    "aidisclose"
    "ktbox"
  ];

  # Example customSources entries:
  # customSources = {
  #   my-github-pkg = {
  #     fetcher = "github";
  #     owner = "author";
  #     repo = "my-pkg";
  #     subdir = ".";
  #   };
  #   my-git-pkg = {
  #     fetcher = "git";
  #     url = "https://example.org/author/my-pkg.git";
  #     fetchSubmodules = false;
  #     subdir = ".";
  #   };
  # };
  customSources = {};
}
