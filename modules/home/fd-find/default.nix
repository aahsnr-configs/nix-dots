# fd (fast `find` replacement) configuration.
# Plain-English summary:
# - Shows hidden files, ignores `.git/` and `*.bak`, and respects `.gitignore` so searches
#   don't drown in `node_modules/` or build artifacts.
{...}: {
  programs.fd = {
    enable = true;
    ignores = [
      ".git/"
      "*.bak"
    ];
    hidden = true;
    extraOptions = [
      "--absolute-path"
    ];
  };
}
