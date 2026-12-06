# Clean-slate Pure Spacemacs / `nix-dots` Emacs + Vim keymap (`keybindings.json`).
#
# Architecture (strict evaluation order: ALL `-command` unbinds strictly precede positive rules):
# 1. `default-unbinds.nix` strips 100% of non-primitive VS Code Linux defaults (~1,000+ core
#    bindings from Microsoft's `defaults-linux.json`), preserving only bare hardware typing &
#    widget keys (Backspace, Delete, Enter/Tab/Escape in popups, bare Arrows/Home/End/PgUp/PgDn).
# 2. `extension-unbinds.nix` strips third-party extension shortcuts (`ms-toolsai.jupyter`,
#    `ms-python.python`, `yzhang.markdown-all-in-one`; `gitlens.keymap = "none"` in `settings.nix`;
#    `ms-toolsai.jupyter-keymap` is omitted from `extensions.nix`).
# 3. Sections below layer a pure Spacemacs/Doom `SPC` + Vim modal + Emacs-popup (`M-x`, `C-g`,
#    `C-n`/`C-p`, `C-j`/`C-k`) keymap on top with zero legacy CUA shortcuts and zero `C-x` chords.
{lib}: let
  defaultUnbinds = import ./default-unbinds.nix {inherit lib;};
  extensionUnbinds = import ./extension-unbinds.nix;

  # Notebook Command Mode (cell selected, not editing cell text, output input, or search box).
  nbCmd = "notebookEditorFocused && !inputFocus && !notebookOutputInputFocused";
  # Any Notebook context (both Cell Edit Mode and Notebook Command Mode).
  nbAny = "notebookEditorFocused && !notebookOutputInputFocused";
  # File Explorer tree focused (not renaming/creating a file in an input box).
  explorerNav = "explorerViewletVisible && filesExplorerFocus && !inputFocus";
  # Non-explorer, non-notebook tree/list views (Search, Problems, Outline, SCM, Tests).
  listNav = "listFocus && !inputFocus && !notebookEditorFocused && !filesExplorerFocus";
in
  defaultUnbinds.coreUnbinds
  ++ extensionUnbinds
  ++ [
    # =========================================================================
    # 1. Emacs Universal & Minibuffer/Popup Controls (`M-x`, `C-g`, `C-n`/`C-p`)
    # =========================================================================
    # `M-x` -> Command Palette (alongside `SPC SPC`)
    {
      key = "alt+x";
      command = "workbench.action.showCommands";
    }

    # `C-g` -> Emacs `keyboard-quit` across popups, widgets, selections, and modals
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
      command = "closeParameterHints";
      when = "editorFocus && parameterHintsVisible";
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
      command = "closeMarkersNavigation";
      when = "editorFocus && markersNavigationVisible";
    }
    {
      key = "ctrl+g";
      command = "closeBreakpointWidget";
      when = "breakpointWidgetVisible && textInputFocus";
    }
    {
      key = "ctrl+g";
      command = "hideCodeActionWidget";
      when = "codeActionMenuVisible";
    }
    {
      key = "ctrl+g";
      command = "notifications.hideToasts";
      when = "notificationToastsVisible";
    }
    {
      key = "ctrl+g";
      command = "notifications.hideList";
      when = "notificationCenterVisible";
    }
    {
      key = "ctrl+g";
      command = "workbench.action.closeModalEditor";
      when = "modalEditorVisible";
    }
    {
      key = "ctrl+g";
      command = "removeSecondaryCursors";
      when = "editorHasMultipleSelections && textInputFocus";
    }
    # Exit VSCodeVim Visual mode cleanly on `C-g` without desyncing Vim mode state.
    {
      key = "ctrl+g";
      command = "extension.vim_escape";
      when = "editorTextFocus && vim.active && (vim.mode == 'Visual' || vim.mode == 'VisualLine' || vim.mode == 'VisualBlock')";
    }
    {
      key = "ctrl+g";
      command = "cancelSelection";
      when = "editorHasSelection && textInputFocus && (!vim.active || vim.mode == 'Insert')";
    }

    # `C-n`/`C-p` and `C-j`/`C-k` -> Next/Previous in QuickOpen, Suggest, Hints, Rename, Find & Lists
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
      key = "ctrl+j";
      command = "quickInput.next";
      when = "inQuickOpen";
    }
    {
      key = "ctrl+k";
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
      key = "ctrl+j";
      command = "selectNextSuggestion";
      when = "suggestWidgetVisible && textInputFocus";
    }
    {
      key = "ctrl+k";
      command = "selectPrevSuggestion";
      when = "suggestWidgetVisible && textInputFocus";
    }
    {
      key = "ctrl+n";
      command = "showNextParameterHint";
      when = "editorFocus && parameterHintsMultipleSignatures && parameterHintsVisible";
    }
    {
      key = "ctrl+p";
      command = "showPrevParameterHint";
      when = "editorFocus && parameterHintsMultipleSignatures && parameterHintsVisible";
    }
    {
      key = "ctrl+n";
      command = "focusNextRenameSuggestion";
      when = "renameInputVisible";
    }
    {
      key = "ctrl+p";
      command = "focusPreviousRenameSuggestion";
      when = "renameInputVisible";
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
      command = "list.focusDown";
      when = "listFocus && !inputFocus && !notebookEditorFocused";
    }
    {
      key = "ctrl+p";
      command = "list.focusUp";
      when = "listFocus && !inputFocus && !notebookEditorFocused";
    }

    # Global Zoom (matches `modules/home/emacs/config/keybinds-config.el`)
    {
      key = "ctrl+=";
      command = "workbench.action.zoomIn";
    }
    {
      key = "ctrl+-";
      command = "workbench.action.zoomOut";
    }
    {
      key = "ctrl+0";
      command = "workbench.action.zoomReset";
    }

    # Integrated Terminal clipboard & universal fallbacks
    {
      key = "ctrl+shift+c";
      command = "workbench.action.terminal.copySelection";
      when = "terminalFocus && terminalHasBeenCreated && terminalTextSelected";
    }
    {
      key = "ctrl+shift+v";
      command = "workbench.action.terminal.paste";
      when = "terminalFocus && terminalHasBeenCreated";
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

    # =========================================================================
    # 2. Pure Vim Keybindings Inside & Across Jupyter Notebooks (Zero Conflicts)
    # =========================================================================
    # 2-level Escape: Insert -> Normal (VSCodeVim `jk` or `Esc`), Normal -> Command Mode (`Esc`).
    # Also keep a `!vim.active` fallback so disabling VSCodeVim never traps focus in cell Edit Mode.
    {
      key = "escape";
      command = "notebook.cell.quitEdit";
      when = "notebookEditorFocused && editorTextFocus && (!vim.active || vim.mode == 'Normal') && !editorHoverVisible && !findWidgetVisible && !suggestWidgetVisible && !editorHasMultipleSelections";
    }
    {
      key = "escape";
      command = "notebook.hideFind";
      when = "notebookEditorFocused && notebookFindWidgetFocused";
    }

    # Enter cell Edit Mode (`i`, `a`, or `Enter`)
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
      key = "enter";
      command = "notebook.cell.edit";
      when = nbCmd;
    }

    # Navigate cells & search in Command Mode (without entering Edit Mode)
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
      key = "n";
      command = "notebook.findNext.fromWidget";
      when = "${nbCmd} && findWidgetVisible";
    }
    {
      key = "shift+n";
      command = "notebook.findPrevious.fromWidget";
      when = "${nbCmd} && findWidgetVisible";
    }

    # Create cells (`o`/`O` code cell + edit; `g o`/`g O` markdown cell + edit)
    {
      key = "o";
      command = "runCommands";
      args = {
        commands = [
          "notebook.cell.insertCodeCellBelow"
          "notebook.cell.edit"
        ];
      };
      when = nbCmd;
    }
    {
      key = "shift+o";
      command = "runCommands";
      args = {
        commands = [
          "notebook.cell.insertCodeCellAbove"
          "notebook.cell.edit"
        ];
      };
      when = nbCmd;
    }
    {
      key = "g o";
      command = "runCommands";
      args = {
        commands = [
          "notebook.cell.insertMarkdownCellBelow"
          "notebook.cell.edit"
        ];
      };
      when = nbCmd;
    }
    {
      key = "g shift+o";
      command = "runCommands";
      args = {
        commands = [
          "notebook.cell.insertMarkdownCellAbove"
          "notebook.cell.edit"
        ];
      };
      when = nbCmd;
    }

    # Convert cell type (instant 1-key toggles, zero conflict with `y y`)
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

    # Edit, clipboard, move & undo/redo in Command Mode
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
      key = "shift+j";
      command = "notebook.cell.joinBelow";
      when = nbCmd;
    }
    {
      key = "[ e";
      command = "notebook.cell.moveUp";
      when = nbCmd;
    }
    {
      key = "] e";
      command = "notebook.cell.moveDown";
      when = nbCmd;
    }
    {
      key = "alt+k";
      command = "notebook.cell.moveUp";
      when = nbCmd;
    }
    {
      key = "alt+j";
      command = "notebook.cell.moveDown";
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

    # Vim Folding (`z c`/`z o`/`z a`/`z m`/`z r` for cell inputs, `z t` for outputs)
    {
      key = "z c";
      command = "notebook.cell.collapseCellInput";
      when = "${nbCmd} && !notebookCellInputIsCollapsed";
    }
    {
      key = "z o";
      command = "notebook.cell.expandCellInput";
      when = "${nbCmd} && notebookCellInputIsCollapsed";
    }
    {
      key = "z a";
      command = "notebook.cell.collapseCellInput";
      when = "${nbCmd} && !notebookCellInputIsCollapsed";
    }
    {
      key = "z a";
      command = "notebook.cell.expandCellInput";
      when = "${nbCmd} && notebookCellInputIsCollapsed";
    }
    {
      key = "z m";
      command = "notebook.cell.collapseAllCellInputs";
      when = nbCmd;
    }
    {
      key = "z r";
      command = "notebook.cell.expandAllCellInputs";
      when = nbCmd;
    }
    {
      key = "z t";
      command = "notebook.cell.collapseCellOutput";
      when = "${nbCmd} && notebookCellHasOutputs && !notebookCellOutputIsCollapsed";
    }
    {
      key = "z t";
      command = "notebook.cell.expandCellOutput";
      when = "${nbCmd} && notebookCellHasOutputs && notebookCellOutputIsCollapsed";
    }

    # Execute cells (`r r`/`r n`/`r a` in Command Mode + `Ctrl+Enter`/`Shift+Enter` everywhere)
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

    # Vim tab & window-split navigation from Notebook Command Mode
    {
      key = "g t";
      command = "workbench.action.nextEditorInGroup";
      when = nbCmd;
    }
    {
      key = "g shift+t";
      command = "workbench.action.previousEditorInGroup";
      when = nbCmd;
    }
    {
      key = "ctrl+w h";
      command = "workbench.action.focusLeftGroup";
      when = nbCmd;
    }
    {
      key = "ctrl+w j";
      command = "workbench.action.focusBelowGroup";
      when = nbCmd;
    }
    {
      key = "ctrl+w k";
      command = "workbench.action.focusAboveGroup";
      when = nbCmd;
    }
    {
      key = "ctrl+w l";
      command = "workbench.action.focusRightGroup";
      when = nbCmd;
    }
    {
      key = "ctrl+w v";
      command = "workbench.action.splitEditorRight";
      when = nbCmd;
    }
    {
      key = "ctrl+w s";
      command = "workbench.action.splitEditorDown";
      when = nbCmd;
    }
    {
      key = "ctrl+w q";
      command = "workbench.action.closeActiveEditor";
      when = nbCmd;
    }
    {
      key = "ctrl+w o";
      command = "workbench.action.closeEditorsInOtherGroups";
      when = nbCmd;
    }
    {
      key = "ctrl+w =";
      command = "workbench.action.evenEditorWidths";
      when = nbCmd;
    }

    # =========================================================================
    # 3. Global Spacemacs Leader (`SPC`) Outside Text Editors
    # =========================================================================
    # Guard every `space` trigger with `!whichkeyVisible` and avoid webviews / Settings UI
    # so `Space` never hijacks typing in Antigravity chat, Data Wrangler, Git Graph, or checkboxes.
    {
      key = "space";
      command = "whichkey.show";
      when = "${nbCmd} && !whichkeyVisible";
    }
    {
      key = "space";
      command = "whichkey.show";
      when = "sideBarFocus && !inputFocus && !whichkeyVisible && !activeWebviewPanelId && !(focusedView =~ /antigravity/i)";
    }
    {
      key = "space";
      command = "whichkey.show";
      when = "panelFocus && !terminalFocus && !inputFocus && !whichkeyVisible && !activeWebviewPanelId";
    }
    {
      key = "space";
      command = "whichkey.show";
      when = "activeEditorGroupEmpty && focusedView == '' && !editorFocus && !terminalFocus && !inputFocus && !inQuickOpen && !notebookEditorFocused && !quickInputVisible && !whichkeyVisible && !inSettingsEditor && !activeWebviewPanelId";
    }

    # =========================================================================
    # 4. Vim File Explorer & Non-Editor Tree/List Navigation
    # =========================================================================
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
      key = "y";
      command = "filesExplorer.copy";
      when = explorerNav;
    }
    {
      key = "x";
      command = "filesExplorer.cut";
      when = explorerNav;
    }
    {
      key = "p";
      command = "filesExplorer.paste";
      when = explorerNav;
    }
    {
      key = "q";
      command = "workbench.action.toggleSidebarVisibility";
      when = explorerNav;
    }

    # Generic Vim navigation in Search / Problems / Outline / SCM / Test Explorer trees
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
