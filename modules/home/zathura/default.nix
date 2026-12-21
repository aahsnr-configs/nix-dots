# Zathura lightweight PDF/document viewer with SyncTeX inverse search back to Emacs.
# Plain-English summary:
# - Recolors PDFs to match the desktop theme while preserving image hues (`recolor-keephue = true`).
# - Ctrl-click inside a LaTeX PDF jumps straight to the matching `.tex` line via `emacsclient`.
{...}: {
  programs.zathura = {
    enable = true;
    options = {
      recolor = true;
      recolor-keephue = true;
      adjust-open = "best-fit";
      pages-per-row = 1;
      first-page-column = "1:1";
      scroll-page-aware = true;
      scroll-full-overlap = 0.01;
      scroll-step = 50;
      scroll-wrap = false;
      render-loading = false;
      guioptions = "";
      window-title-basename = true;
      statusbar-home-tilde = true;
      statusbar-h-padding = 8;
      statusbar-v-padding = 8;
      incremental-search = true;
      search-hadjust = true;
      selection-clipboard = "clipboard";
      dbus-service = true;
      synctex = true;
      synctex-editor-command = "emacsclient --no-wait +%{line} '%{input}'";
    };
  };
}
