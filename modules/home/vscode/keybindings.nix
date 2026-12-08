# Targeted Spacemacs/Doom `SPC` + Jupyter Vim + Emacs popup keybindings (`keybindings.json`).
# Preserves VS Code's built-in defaults (clipboard, undo, widget keys, etc.) and unbinds only
# the handful of shortcuts that directly collide with Vim/Notebook/Antigravity ergonomics.
let
  nbCmd = "notebookEditorFocused && !inputFocus && !notebookOutputInputFocused";
  nbAny = "notebookEditorFocused && !notebookOutputInputFocused";
  explorerNav = "explorerViewletVisible && filesExplorerFocus && !inputFocus";
  listNav = "listFocus && !inputFocus && !notebookEditorFocused && !filesExplorerFocus";
in [
  # --- Minimal collision unbinds (must precede positive bindings) ---
  {
    key = "escape";
    command = "-notebook.cell.quitEdit";
  }
  {
    key = "y";
    command = "-notebook.cell.changeToCode";
  }
  {
    key = "ctrl+l";
    command = "-notebook.centerActiveCell";
  }
  {
    key = "ctrl+b";
    command = "-markdown.extension.editing.toggleBold";
  }
  {
    key = "ctrl+i";
    command = "-markdown.extension.editing.toggleItalic";
  }

  # --- Emacs popup / universal helpers (`M-x`, `C-g`, `C-n`/`C-p`, Antigravity) ---
  {
    key = "alt+x";
    command = "workbench.action.showCommands";
  }
  {
    key = "ctrl+g";
    command = "workbench.action.closeQuickOpen";
    when = "inQuickOpen";
  }
  {
    key = "ctrl+g";
    command = "hideSuggestWidget";
    when = "suggestWidgetVisible && textInputFocus";
  }
  {
    key = "ctrl+g";
    command = "closeFindWidget";
    when = "editorFocus && findWidgetVisible && !isComposing";
  }
  {
    key = "ctrl+g";
    command = "notebook.hideFind";
    when = "notebookEditorFocused && notebookFindWidgetFocused";
  }
  {
    key = "ctrl+g";
    command = "cancelRenameInput";
    when = "editorFocus && renameInputVisible";
  }
  {
    key = "ctrl+g";
    command = "closeReferenceSearch";
    when = "referenceSearchVisible && !config.editor.stablePeek";
  }
  {
    key = "ctrl+g";
    command = "hideCodeActionWidget";
    when = "codeActionMenuVisible";
  }
  {
    key = "ctrl+g";
    command = "extension.vim_escape";
    when = "editorTextFocus && vim.active && (vim.mode == 'Visual' || vim.mode == 'VisualLine' || vim.mode == 'VisualBlock')";
  }
  {
    key = "ctrl+n";
    command = "quickInput.next";
    when = "inQuickOpen";
  }
  {
    key = "ctrl+p";
    command = "quickInput.previous";
    when = "inQuickOpen";
  }
  {
    key = "ctrl+n";
    command = "selectNextSuggestion";
    when = "suggestWidgetVisible && textInputFocus";
  }
  {
    key = "ctrl+p";
    command = "selectPrevSuggestion";
    when = "suggestWidgetVisible && textInputFocus";
  }
  {
    key = "ctrl+n";
    command = "editor.action.nextMatchFindAction";
    when = "findInputFocussed";
  }
  {
    key = "ctrl+p";
    command = "editor.action.previousMatchFindAction";
    when = "findInputFocussed";
  }
  {
    key = "ctrl+n";
    command = "notebook.findNext.fromWidget";
    when = "notebookEditorFocused && notebookFindWidgetFocused";
  }
  {
    key = "ctrl+p";
    command = "notebook.findPrevious.fromWidget";
    when = "notebookEditorFocused && notebookFindWidgetFocused";
  }
  {
    key = "ctrl+shift+t";
    command = "workbench.action.terminal.toggleTerminal";
  }
  {
    key = "ctrl+l";
    command = "antigravity.toggleChatFocus";
    when = "!terminalFocus";
  }
  {
    key = "ctrl+shift+l";
    command = "antigravity.startNewConversation";
  }

  # --- Jupyter Notebook Vim ergonomics ---
  {
    key = "escape";
    command = "notebook.cell.quitEdit";
    when = "notebookEditorFocused && editorTextFocus && (!vim.active || vim.mode == 'Normal') && !editorHoverVisible && !findWidgetVisible && !suggestWidgetVisible && !editorHasMultipleSelections";
  }
  {
    key = "i";
    command = "notebook.cell.edit";
    when = nbCmd;
  }
  {
    key = "a";
    command = "notebook.cell.edit";
    when = nbCmd;
  }
  {
    key = "j";
    command = "list.focusDown";
    when = nbCmd;
  }
  {
    key = "k";
    command = "list.focusUp";
    when = nbCmd;
  }
  {
    key = "g g";
    command = "notebook.focusTop";
    when = nbCmd;
  }
  {
    key = "shift+g";
    command = "notebook.focusBottom";
    when = nbCmd;
  }
  {
    key = "ctrl+d";
    command = "list.focusPageDown";
    when = nbCmd;
  }
  {
    key = "ctrl+u";
    command = "list.focusPageUp";
    when = nbCmd;
  }
  {
    key = "z z";
    command = "notebook.centerActiveCell";
    when = nbCmd;
  }
  {
    key = "/";
    command = "notebook.find";
    when = nbCmd;
  }
  {
    key = "o";
    command = "runCommands";
    args.commands = [
      "notebook.cell.insertCodeCellBelow"
      "notebook.cell.edit"
    ];
    when = nbCmd;
  }
  {
    key = "shift+o";
    command = "runCommands";
    args.commands = [
      "notebook.cell.insertCodeCellAbove"
      "notebook.cell.edit"
    ];
    when = nbCmd;
  }
  {
    key = "g o";
    command = "runCommands";
    args.commands = [
      "notebook.cell.insertMarkdownCellBelow"
      "notebook.cell.edit"
    ];
    when = nbCmd;
  }
  {
    key = "g shift+o";
    command = "runCommands";
    args.commands = [
      "notebook.cell.insertMarkdownCellAbove"
      "notebook.cell.edit"
    ];
    when = nbCmd;
  }
  {
    key = "m";
    command = "notebook.cell.changeToMarkdown";
    when = "${nbCmd} && notebookCellType == 'code'";
  }
  {
    key = "c";
    command = "notebook.cell.changeToCode";
    when = "${nbCmd} && notebookCellType == 'markup'";
  }
  {
    key = "d d";
    command = "notebook.cell.cut";
    when = nbCmd;
  }
  {
    key = "x";
    command = "notebook.cell.delete";
    when = nbCmd;
  }
  {
    key = "y y";
    command = "notebook.cell.copy";
    when = nbCmd;
  }
  {
    key = "p";
    command = "notebook.cell.paste";
    when = nbCmd;
  }
  {
    key = "shift+p";
    command = "notebook.cell.pasteAbove";
    when = nbCmd;
  }
  {
    key = "u";
    command = "undo";
    when = nbCmd;
  }
  {
    key = "ctrl+r";
    command = "redo";
    when = nbCmd;
  }
  {
    key = "r r";
    command = "notebook.cell.execute";
    when = nbCmd;
  }
  {
    key = "r n";
    command = "notebook.cell.executeAndSelectBelow";
    when = nbCmd;
  }
  {
    key = "r a";
    command = "notebook.execute";
    when = nbCmd;
  }
  {
    key = "ctrl+enter";
    command = "notebook.cell.execute";
    when = nbAny;
  }
  {
    key = "shift+enter";
    command = "notebook.cell.executeAndSelectBelow";
    when = nbAny;
  }

  # --- Global `SPC` (`whichkey.show`) outside text editors ---
  {
    key = "space";
    command = "whichkey.show";
    when = "${nbCmd} && !whichkeyActive";
  }
  {
    key = "space";
    command = "whichkey.show";
    when = "sideBarFocus && !inputFocus && !whichkeyActive && !activeWebviewPanelId && focusedView != 'workbench.debug.viewlet.breakpoints' && !(focusedView =~ /antigravity|webview|gitlens|datawrangler/i)";
  }
  {
    key = "space";
    command = "whichkey.show";
    when = "panelFocus && !terminalFocus && !inputFocus && !whichkeyActive && !activeWebviewPanelId";
  }
  {
    key = "space";
    command = "whichkey.show";
    when = "activeEditorGroupEmpty && focusedView == '' && !editorFocus && !terminalFocus && !inputFocus && !inQuickOpen && !notebookEditorFocused && !quickInputVisible && !whichkeyActive && !inSettingsEditor && !activeWebviewPanelId";
  }

  # --- Explorer & Tree/List Vim navigation ---
  {
    key = "j";
    command = "list.focusDown";
    when = explorerNav;
  }
  {
    key = "k";
    command = "list.focusUp";
    when = explorerNav;
  }
  {
    key = "h";
    command = "list.collapse";
    when = explorerNav;
  }
  {
    key = "l";
    command = "list.select";
    when = explorerNav;
  }
  {
    key = "g g";
    command = "list.focusFirst";
    when = explorerNav;
  }
  {
    key = "shift+g";
    command = "list.focusLast";
    when = explorerNav;
  }
  {
    key = "/";
    command = "list.find";
    when = explorerNav;
  }
  {
    key = "a";
    command = "explorer.newFile";
    when = explorerNav;
  }
  {
    key = "shift+a";
    command = "explorer.newFolder";
    when = explorerNav;
  }
  {
    key = "r";
    command = "renameFile";
    when = explorerNav;
  }
  {
    key = "d";
    command = "deleteFile";
    when = explorerNav;
  }
  {
    key = "j";
    command = "list.focusDown";
    when = listNav;
  }
  {
    key = "k";
    command = "list.focusUp";
    when = listNav;
  }
  {
    key = "h";
    command = "list.collapse";
    when = listNav;
  }
  {
    key = "l";
    command = "list.expand";
    when = listNav;
  }
  {
    key = "g g";
    command = "list.focusFirst";
    when = listNav;
  }
  {
    key = "shift+g";
    command = "list.focusLast";
    when = listNav;
  }
  {
    key = "/";
    command = "list.find";
    when = listNav;
  }
]
