# Global Python 3.13 scientific/testing environment plus typechecker (basedpyright) and linter (ruff).
# Project-specific environments should still use `uv` or `pixi` (and `nix-ld` supports native wheels).
{pkgs, ...}: {
  home.packages = with pkgs; [
    basedpyright
    ruff
    mutmut
    (python313.withPackages (python-pkgs:
      with python-pkgs; [
        jupyter
        numpy
        pandas
        matplotlib
        scipy
        seaborn
        scikit-learn
        requests
        pillow
        pip
        pytest
        debugpy
        hypothesis
        coverage
        pytest-cov
        pytest-benchmark
        pytest-xdist
      ]))
  ];
}
