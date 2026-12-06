# Explicit `-command` unbinds for non-primitive shortcuts contributed by our
# installed third-party extensions (verified against upstream `package.json` manifests).
#
# Notes:
# - `ms-toolsai.jupyter-keymap` is omitted from `extensions.nix` completely.
# - `eamodio.gitlens` shortcuts are disabled natively via `"gitlens.keymap" = "none";` in `settings.nix`.
# - `vscodevim.vim`, `VSpaceCode.whichkey`, and `Google.google-antigravity` remain active.
# - Typing primitives (`enter`/`tab`/`shift+tab`/`backspace` in Markdown lists and Python REPLs)
#   are intentionally preserved.
let
  unbind = key: command: {
    inherit key;
    command = "-${command}";
  };
in [
  # ===========================================================================
  # `ms-toolsai.jupyter` (23 defaults from microsoft/vscode-jupyter/package.json)
  # ===========================================================================
  (unbind "shift+enter" "jupyter.execSelectionInteractive")
  (unbind "shift+enter" "jupyter.runcurrentcelladvance")
  (unbind "ctrl+enter" "jupyter.runcurrentcell")
  (unbind "alt+enter" "jupyter.runcurrentcellandaddbelow")
  (unbind "ctrl+enter" "jupyter.runByLineStop")
  (unbind "ctrl+alt+shift+enter" "jupyter.runAndDebugCell")
  (unbind "f10" "jupyter.runByLine")
  (unbind "f10" "jupyter.runByLineNext")
  (unbind "ctrl+; s" "jupyter.insertCellBelowPosition")
  (unbind "ctrl+; b" "jupyter.insertCellBelow")
  (unbind "ctrl+; a" "jupyter.insertCellAbove")
  (unbind "ctrl+; x" "jupyter.deleteCells")
  (unbind "ctrl+; u" "jupyter.moveCellsUp")
  (unbind "ctrl+; d" "jupyter.moveCellsDown")
  (unbind "ctrl+; m" "jupyter.changeCellToMarkdown")
  (unbind "ctrl+; c" "jupyter.changeCellToCode")
  (unbind "ctrl+alt+shift+[" "jupyter.extendSelectionByCellAbove")
  (unbind "ctrl+alt+shift+]" "jupyter.extendSelectionByCellBelow")
  (unbind "ctrl+alt+]" "jupyter.gotoNextCellInFile")
  (unbind "ctrl+alt+[" "jupyter.gotoPrevCellInFile")
  (unbind "ctrl+alt+\\" "jupyter.selectCellContents")
  (unbind "ctrl+alt+shift+\\" "jupyter.selectCell")
  (unbind "ctrl+r" "jupyter.refreshDataViewer")

  # ===========================================================================
  # `ms-python.python` (microsoft/vscode-python/package.json)
  # ===========================================================================
  (unbind "shift+enter" "python.execSelectionInTerminal")
  (unbind "shift+enter" "python.execInREPL")

  # ===========================================================================
  # `yzhang.markdown-all-in-one` (yzhang-gh/vscode-markdown/package.json)
  # Strips `ctrl+b`/`ctrl+i`/`ctrl+m`/`alt+s`/`alt+c` etc. so Vim (`<C-b>`, `<C-i>`)
  # and `SPC m M ...` own Markdown formatting cleanly without CUA clashes.
  # ===========================================================================
  (unbind "ctrl+b" "markdown.extension.editing.toggleBold")
  (unbind "ctrl+i" "markdown.extension.editing.toggleItalic")
  (unbind "alt+s" "markdown.extension.editing.toggleStrikethrough")
  (unbind "ctrl+shift+]" "markdown.extension.editing.toggleHeadingUp")
  (unbind "ctrl+shift+[" "markdown.extension.editing.toggleHeadingDown")
  (unbind "ctrl+m" "markdown.extension.editing.toggleMath")
  (unbind "ctrl+enter" "markdown.extension.onCtrlEnterKey")
  (unbind "shift+enter" "markdown.extension.onShiftEnterKey")
  (unbind "alt+up" "markdown.extension.onMoveLineUp")
  (unbind "alt+down" "markdown.extension.onMoveLineDown")
  (unbind "ctrl+shift+alt+up" "markdown.extension.onCopyLineUp")
  (unbind "ctrl+shift+alt+down" "markdown.extension.onCopyLineDown")
  (unbind "ctrl+]" "markdown.extension.onIndentLines")
  (unbind "ctrl+[" "markdown.extension.onOutdentLines")
  (unbind "alt+c" "markdown.extension.checkTaskList")
  (unbind "ctrl+shift+v" "markdown.extension.closePreview")
  (unbind "ctrl+k v" "markdown.extension.closePreview")
  (unbind "ctrl+v" "markdown.extension.editing.paste")
]
