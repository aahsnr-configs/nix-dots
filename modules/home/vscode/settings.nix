# Declarative VS Code `settings.json` for nix-dots.
# Note: Stylix (`stylix.autoEnable = true`) owns `workbench.colorTheme` ("Stylix" —
# Velvet Chrome / Molten Dusk / Flamingo Noir) and `editor.fontFamily` /
# `terminal.integrated.fontFamily` ("JetBrainsMono Nerd Font"), so we intentionally
# avoid hardcoding those keys here and only add gentle `[Stylix]` highlight polish.
{
  config,
  lib,
  pkgs,
}: let
  hasStylixColors = config.lib ? stylix && config.lib.stylix ? colors;
  stylixColorCustomizations = lib.optionalAttrs hasStylixColors {
    "workbench.colorCustomizations" = {
      "[Stylix]" = {
        "editor.wordHighlightBackground" = "#${config.lib.stylix.colors.base02}66";
        "editor.wordHighlightStrongBackground" = "#${config.lib.stylix.colors.base0D}33";
        "editor.hoverHighlightBackground" = "#${config.lib.stylix.colors.base02}66";
      };
    };
  };

  cmd = key: name: command: {
    inherit key name command;
    type = "command";
  };

  menu = key: name: bindings: {
    inherit key name bindings;
    type = "bindings";
  };

  # Shared submenus reused across both Spacemacs and `nix-dots` Emacs prefixes (zero drift).
  antigravityBindings = [
    (cmd "a" "Toggle Antigravity chat" "antigravity.toggleChatFocus")
    (cmd "c" "Toggle Antigravity chat" "antigravity.toggleChatFocus")
    (cmd "n" "New Antigravity conversation" "antigravity.startNewConversation")
    (cmd "s" "Insert selection to chat" "antigravity.insertSnippet")
    (cmd "t" "Insert terminal output to chat" "antigravity.insertTerminalSnippet")
    (cmd "y" "Accept focused diff hunk" "antigravity.inlineDiff.acceptFocusedHunk")
    (cmd "x" "Reject focused diff hunk" "antigravity.inlineDiff.rejectFocusedHunk")
    (cmd "u" "Undo inline diff decision" "antigravity.inlineDiff.undo")
    (cmd "!" "Interrupt running agent" "antigravity.dynamic.interruptAgent")
  ];

  jupyterAppBindings = [
    (cmd "k" "Select kernel" "notebook.selectKernel")
    (cmd "n" "New Jupyter notebook" "jupyter.createnewnotebook")
    (cmd "o" "Clear all cell outputs" "notebook.clearAllCellsOutputs")
    (cmd "r" "Restart kernel" "jupyter.restartkernel")
    (cmd "v" "Open Variables view" "jupyter.openVariableView")
    (cmd "x" "Interrupt kernel" "jupyter.interruptkernel")
  ];

  debugBindings = [
    (cmd "d" "Start debugging" "workbench.action.debug.start")
    (cmd "r" "Run without debugging" "workbench.action.debug.run")
    (cmd "R" "Restart debugger" "workbench.action.debug.restart")
    (cmd "c" "Continue" "workbench.action.debug.continue")
    (cmd "n" "Step over" "workbench.action.debug.stepOver")
    (cmd "s" "Step into" "workbench.action.debug.stepInto")
    (cmd "o" "Step out" "workbench.action.debug.stepOut")
    (cmd "p" "Pause" "workbench.action.debug.pause")
    (cmd "q" "Stop debugger" "workbench.action.debug.stop")
    (cmd "b" "Toggle breakpoint" "editor.debug.action.toggleBreakpoint")
    (cmd "B" "Conditional breakpoint" "editor.debug.action.conditionalBreakpoint")
    (cmd "C" "Remove all breakpoints" "workbench.debug.viewlet.action.removeAllBreakpoints")
    (cmd "i" "Debug sidebar" "workbench.view.debug")
    (cmd "e" "Debug console / REPL" "workbench.debug.action.toggleRepl")
  ];

  testBindings = [
    (cmd "t" "Run test at cursor" "testing.runAtCursor")
    (cmd "f" "Run tests in current file" "testing.runCurrentFile")
    (cmd "a" "Run all tests" "testing.runAll")
    (cmd "l" "Rerun last test run" "testing.reRunLastRun")
    (cmd "d" "Debug test at cursor" "testing.debugAtCursor")
    (cmd "D" "Debug tests in file" "testing.debugCurrentFile")
    (cmd "x" "Cancel test run" "testing.cancelRun")
    (cmd "o" "Show test output" "testing.showMostRecentOutput")
    (cmd "e" "Test Explorer view" "workbench.view.testing.focus")
    (cmd "n" "Next test failure" "testing.goToNextMessage")
    (cmd "p" "Previous test failure" "testing.goToPreviousMessage")
  ];
in
  {
    # =========================================================================
    # 1. Zero Telemetry, Zero Experiments & Zero Update Nagging
    # =========================================================================
    # Note: `update.mode = "none"` and `extensions.autoCheckUpdates = false` are injected
    # automatically by Home Manager via `enableUpdateCheck = false` / `enableExtensionUpdateCheck = false`.
    "telemetry.telemetryLevel" = "off";
    "telemetry.feedback.enabled" = false;
    "workbench.enableExperiments" = false;
    "workbench.settings.enableNaturalLanguageSearch" = false;
    "update.showReleaseNotes" = false;
    "extensions.autoUpdate" = false;
    "extensions.ignoreRecommendations" = true;
    "python.experiments.enabled" = false;
    "python.experiments.optOutFrom" = ["All"];
    "jupyter.experiments.enabled" = false;
    "gitlens.telemetry.enabled" = false;

    # =========================================================================
    # 2. Completely Disable GitHub Copilot & Built-in VS Code AI Features
    # =========================================================================
    # VS Code 1.104+ master kill switch: hides Chat UI, stops inline suggestions,
    # and disables bundled Copilot extensions & background processes (without
    # setting orphaned `github.copilot.*` keys that emit Unknown Setting warnings).
    "chat.disableAIFeatures" = true;
    "chat.commandCenter.enabled" = false;
    "chat.agent.enabled" = false;
    "chat.autopilot.enabled" = false;
    "chat.detectParticipant.enabled" = false;
    "chat.mcp.access" = "none";
    "extensions.allowed" = {
      "GitHub.copilot" = false;
      "GitHub.copilot-chat" = false;
      "*" = true;
    };
    "workbench.settings.showAISearchToggle" = false;
    "git.addAICoAuthor" = "off";

    # =========================================================================
    # 3. Google Antigravity Configuration
    # =========================================================================
    "antigravity.enableInlineDiff" = true;
    "antigravity.autoOpenFiles" = false;
    # IMPORTANT: Do NOT use `"afterDelay"` here — upstream `Google.google-antigravity`
    # auto-reverts inline agent diffs after 1s when `files.autoSave = "afterDelay"`.
    "files.autoSave" = "onFocusChange";

    # =========================================================================
    # 4. VSCodeVim Modal Editing (matches Emacs `evil-escape` `jk` & leader `SPC`)
    # =========================================================================
    "vim.leader" = "<space>";
    "vim.useSystemClipboard" = true;
    "vim.hlsearch" = true;
    "vim.incsearch" = true;
    "vim.ignorecase" = true;
    "vim.smartcase" = true;
    "vim.surround" = true;
    # Use `sneak` (`s`/`S`) instead of `easymotion` so EasyMotion's implicit `<leader><leader>`
    # never adds timeout lag to our instant `SPC` -> `whichkey.show` trigger.
    "vim.easymotion" = false;
    "vim.sneak" = true;
    "vim.smartRelativeLine" = true;
    "vim.highlightedyank.enable" = true;
    "vim.highlightedyank.duration" = 180;
    "vim.foldfix" = true;

    # Pure Vim owns all classic Vim Ctrl bindings (`<C-a>`, `<C-b>`, `<C-d>`, `<C-e>`, `<C-f>`,
    # `<C-i>`, `<C-o>`, `<C-r>`, `<C-u>`, `<C-v>`, `<C-w>`, `<C-x>`, `<C-y>`) inside editors,
    # releasing only `C-g` (Emacs quit/cancel) and `C-l` (Antigravity chat toggle).
    # (VSCodeVim does not intercept `C-S-l`, `C-S-t`, `C-=`, `C--`, or `C-0`.)
    "vim.handleKeys" = {
      "<C-g>" = false;
      "<C-l>" = false;
    };

    "vim.insertModeKeyBindings" = [
      {
        before = ["j" "k"];
        after = ["<Esc>"];
      }
    ];

    "vim.normalModeKeyBindingsNonRecursive" = [
      {
        before = ["<space>"];
        commands = ["whichkey.show"];
      }
      {
        before = ["g" "r"];
        commands = ["editor.action.goToReferences"];
      }
      {
        before = ["g" "I"];
        commands = ["editor.action.goToImplementation"];
      }
      {
        before = ["K"];
        commands = ["editor.action.showHover"];
      }
      {
        before = ["[" "d"];
        commands = ["editor.action.marker.prev"];
      }
      {
        before = ["]" "d"];
        commands = ["editor.action.marker.next"];
      }
    ];

    "vim.visualModeKeyBindingsNonRecursive" = [
      {
        before = ["<space>"];
        commands = ["whichkey.show"];
      }
    ];

    # =========================================================================
    # 5. Unified Mnemonic Spacemacs + `nix-dots` Emacs Leader Tree (`whichkey`)
    # =========================================================================
    "whichkey.delay" = 120;
    "whichkey.sortOrder" = "alphabetically";
    "whichkey.bindings" = [
      # --- Top-Level Iconic Spacemacs / Doom Bindings ---
      (cmd " " "M-x (Command Palette)" "workbench.action.showCommands")
      (cmd "\t" "Last buffer" "workbench.action.openPreviousRecentlyUsedEditorInGroup")
      (cmd "'" "Toggle terminal (shell-pop)" "workbench.action.terminal.toggleTerminal")
      (cmd ";" "Toggle line comment" "editor.action.commentLine")
      (cmd ":" "Command Palette" "workbench.action.showCommands")
      (cmd "." "Find file" "workbench.action.quickOpen")
      (cmd "/" "Search project" "workbench.action.findInFiles")
      (cmd "," "Switch buffer" "workbench.action.showAllEditors")
      (cmd "0" "Focus Explorer" "workbench.view.explorer")
      (cmd "1" "Window 1" "workbench.action.focusFirstEditorGroup")
      (cmd "2" "Window 2" "workbench.action.focusSecondEditorGroup")
      (cmd "3" "Window 3" "workbench.action.focusThirdEditorGroup")
      (cmd "4" "Window 4" "workbench.action.focusFourthEditorGroup")

      # --- `SPC a`: +applications (Spacemacs) ---
      (menu "a" "+applications" [
        (menu "a" "+antigravity" antigravityBindings)
        (menu "j" "+jupyter" jupyterAppBindings)
        (cmd "T" "Toggle terminal" "workbench.action.terminal.toggleTerminal")
        (cmd "g" "Git Graph" "git-graph.view")
        (cmd "x" "Extensions" "workbench.view.extensions")
      ])

      # --- `SPC b`: +buffer ---
      (menu "b" "+buffer" [
        (cmd "b" "Switch buffer" "workbench.action.showAllEditors")
        (cmd "d" "Close buffer" "workbench.action.closeActiveEditor")
        (cmd "k" "Kill buffer" "workbench.action.closeActiveEditor")
        (cmd "K" "Close other buffers" "workbench.action.closeOtherEditors")
        (cmd "x" "Close all buffers" "workbench.action.closeAllEditors")
        (cmd "n" "Next buffer" "workbench.action.nextEditor")
        (cmd "p" "Previous buffer" "workbench.action.previousEditor")
        (cmd "l" "Last buffer" "workbench.action.openPreviousRecentlyUsedEditorInGroup")
        (cmd "s" "Save buffer" "workbench.action.files.save")
        (cmd "S" "Save all buffers" "workbench.action.files.saveAll")
        (cmd "r" "Revert buffer" "workbench.action.files.revert")
        (cmd "N" "New untitled buffer" "workbench.action.files.newUntitledFile")
        (cmd "u" "Reopen closed buffer" "workbench.action.reopenClosedEditor")
        (cmd "P" "Pin buffer" "workbench.action.pinEditor")
        (cmd "U" "Unpin buffer" "workbench.action.unpinEditor")
      ])

      # --- `SPC c`: +code (`nix-dots` Emacs `dev-config.el` parity) ---
      (menu "c" "+code" [
        (cmd "a" "Code action (lightbulb)" "editor.action.quickFix")
        (cmd "r" "Rename symbol" "editor.action.rename")
        (cmd "f" "Format document" "editor.action.formatDocument")
        (cmd "i" "Organize imports" "editor.action.organizeImports")
        (cmd "D" "Find references" "editor.action.goToReferences")
        (cmd "A" "Workspace symbols" "workbench.action.showAllSymbols")
        (cmd "o" "Outline / symbols" "workbench.action.gotoSymbol")
        (cmd "x" "Problems panel" "workbench.actions.view.problems")
        (cmd "e" "Next diagnostic" "editor.action.marker.next")
        (cmd "E" "Previous diagnostic" "editor.action.marker.prev")
        (cmd ";" "Toggle block comment" "editor.action.blockComment")
        (menu "g" "+goto" [
          (cmd "d" "Go to definition" "editor.action.revealDefinition")
          (cmd "D" "Go to declaration" "editor.action.revealDeclaration")
          (cmd "t" "Go to type definition" "editor.action.goToTypeDefinition")
          (cmd "i" "Go to implementation" "editor.action.goToImplementation")
          (cmd "r" "Go to references" "editor.action.goToReferences")
          (cmd "p" "Peek definition" "editor.action.peekDefinition")
        ])
        (menu "v" "+multi-cursor" [
          (cmd "v" "Match symbol & next" "editor.action.addSelectionToNextFindMatch")
          (cmd "a" "Select all matches" "editor.action.selectHighlights")
          (cmd "j" "Add cursor below" "editor.action.insertCursorBelow")
          (cmd "k" "Add cursor above" "editor.action.insertCursorAbove")
          (cmd "q" "Cancel multi-cursors" "removeSecondaryCursors")
        ])
        (menu "d" "+debug" debugBindings)
        (menu "t" "+test" testBindings)
      ])

      # --- `SPC d`: +debug (Spacemacs alias to shared `debugBindings`) ---
      (menu "d" "+debug" debugBindings)

      # --- `SPC e`: +errors (Spacemacs diagnostics) ---
      (menu "e" "+errors" [
        (cmd "l" "Problems panel" "workbench.actions.view.problems")
        (cmd "n" "Next error" "editor.action.marker.next")
        (cmd "p" "Previous error" "editor.action.marker.prev")
        (cmd "N" "Next error in workspace" "editor.action.marker.nextInFiles")
        (cmd "P" "Previous error in workspace" "editor.action.marker.prevInFiles")
        (cmd "f" "Quick fix" "editor.action.quickFix")
        (cmd "t" "Toggle Error Lens" "errorLens.toggle")
      ])

      # --- `SPC f`: +file ---
      (menu "f" "+file" [
        (cmd "f" "Find file" "workbench.action.quickOpen")
        (cmd "s" "Save file" "workbench.action.files.save")
        (cmd "S" "Save all files" "workbench.action.files.saveAll")
        (cmd "a" "Save as" "workbench.action.files.saveAs")
        (cmd "n" "New file" "workbench.action.files.newUntitledFile")
        (cmd "r" "Recent files & workspaces" "workbench.action.openRecent")
        (cmd "t" "Toggle file tree (Explorer)" "workbench.action.toggleSidebarVisibility")
        (cmd "T" "Reveal file in tree" "workbench.files.action.showActiveFileInExplorer")
        (cmd "o" "Reveal file in OS" "revealFileInOS")
        (cmd "d" "Close active file" "workbench.action.closeActiveEditor")
        (cmd "y" "Copy file path" "copyFilePath")
        (cmd "Y" "Copy relative path" "copyRelativeFilePath")
        (cmd "v" "Revert file" "workbench.action.files.revert")
      ])

      # --- `SPC g`: +git (`nix-dots` Emacs `vc-projects-config.el` parity) ---
      (menu "g" "+git" [
        (cmd "s" "Source Control (SCM)" "workbench.view.scm")
        (cmd "g" "Git Graph" "git-graph.view")
        (cmd "c" "Commit" "git.commit")
        (cmd "C" "Commit (amend)" "git.commitStagedAmend")
        (cmd "p" "Push" "git.push")
        (cmd "P" "Pull" "git.pull")
        (cmd "f" "Fetch" "git.fetch")
        (cmd "b" "Checkout branch" "git.checkout")
        (cmd "B" "Toggle GitLens blame" "gitlens.toggleFileBlame")
        (cmd "l" "File history (GitLens)" "gitlens.showQuickFileHistory")
        (cmd "L" "Branch history (GitLens)" "gitlens.showQuickBranchHistory")
        (cmd "d" "Diff active file" "git.openChange")
        (cmd "n" "Next hunk" "workbench.action.editor.nextChange")
        (cmd "N" "Previous hunk" "workbench.action.editor.previousChange")
        (cmd "S" "Stage hunk" "git.stageSelectedRanges")
        (cmd "R" "Revert hunk" "git.revertSelectedRanges")
        (cmd "H" "Preview hunk" "editor.action.dirtydiff.next")
      ])

      # --- `SPC h`: +help / inspect (Emacs parity) ---
      (menu "h" "+help" [
        (cmd "k" "Keyboard shortcuts (UI)" "workbench.action.openGlobalKeybindings")
        (cmd "K" "Keyboard shortcuts (JSON)" "workbench.action.openGlobalKeybindingsFile")
        (cmd "s" "Settings (UI)" "workbench.action.openSettings2")
        (cmd "S" "Settings (JSON)" "workbench.action.openSettingsJson")
        (cmd "e" "Extensions" "workbench.view.extensions")
        (cmd "c" "Inspect context keys" "workbench.action.inspectContextKeys")
        (cmd "t" "Toggle developer tools" "workbench.action.toggleDevTools")
        (cmd "r" "Reload window" "workbench.action.reloadWindow")
      ])

      # --- `SPC j`: +jump (Spacemacs) ---
      (menu "j" "+jump" [
        (cmd "l" "Go to line" "workbench.action.gotoLine")
        (cmd "i" "Go to symbol in file" "workbench.action.gotoSymbol")
        (cmd "I" "Go to symbol in workspace" "workbench.action.showAllSymbols")
        (cmd "f" "Go to file" "workbench.action.quickOpen")
        (cmd "b" "Jump back" "workbench.action.navigateBack")
        (cmd "n" "Jump forward" "workbench.action.navigateForward")
        (cmd "e" "Jump to next error" "editor.action.marker.next")
      ])

      # --- `SPC m`: +major-mode (Jupyter / Python / Markdown) ---
      (menu "m" "+major-mode" [
        (cmd "m" "Cell to Markdown" "notebook.cell.changeToMarkdown")
        (cmd "c" "Cell to Code" "notebook.cell.changeToCode")
        (cmd "s" "Split cell" "notebook.cell.split")
        (cmd "j" "Join with cell below" "notebook.cell.joinBelow")
        (cmd "o" "Insert code cell below" "notebook.cell.insertCodeCellBelow")
        (cmd "O" "Insert code cell above" "notebook.cell.insertCodeCellAbove")
        (cmd "g" "Insert markdown cell below" "notebook.cell.insertMarkdownCellBelow")
        (cmd "G" "Insert markdown cell above" "notebook.cell.insertMarkdownCellAbove")
        (cmd "r" "Run cell" "notebook.cell.execute")
        (cmd "n" "Run cell & advance" "notebook.cell.executeAndSelectBelow")
        (cmd "a" "Run all cells" "notebook.execute")
        (cmd "A" "Run cells above" "notebook.cell.executeCellsAbove")
        (cmd "B" "Run cell and below" "notebook.cell.executeCellAndBelow")
        (cmd "e" "Eval selection in Python REPL" "python.execSelectionInTerminal")
        (cmd "E" "Eval selection in Interactive Window" "jupyter.execSelectionInteractive")
        (cmd "k" "Restart kernel" "jupyter.restartkernel")
        (cmd "K" "Select kernel" "notebook.selectKernel")
        (cmd "x" "Interrupt kernel" "jupyter.interruptkernel")
        (cmd "v" "Open Variables view" "jupyter.openVariableView")
        (cmd "f" "Format notebook" "notebook.format")
        (cmd "i" "Organize imports" "editor.action.organizeImports")
        (cmd "l" "Clear all cell outputs" "notebook.clearAllCellsOutputs")
        (menu "M" "+markdown" [
          (cmd "p" "Open Markdown preview" "markdown.showPreview")
          (cmd "s" "Markdown preview to side" "markdown.showPreviewToSide")
          (cmd "c" "Close Markdown preview" "markdown.extension.closePreview")
          (cmd "b" "Toggle bold" "markdown.extension.editing.toggleBold")
          (cmd "i" "Toggle italic" "markdown.extension.editing.toggleItalic")
          (cmd "S" "Toggle strikethrough" "markdown.extension.editing.toggleStrikethrough")
          (cmd "t" "Toggle task checkbox" "markdown.extension.checkTaskList")
          (cmd "m" "Toggle math" "markdown.extension.editing.toggleMath")
          (cmd "]" "Promote heading" "markdown.extension.editing.toggleHeadingUp")
          (cmd "[" "Demote heading" "markdown.extension.editing.toggleHeadingDown")
        ])
      ])

      # --- `SPC o`: +open (`nix-dots` Emacs / Doom parity) ---
      (menu "o" "+open" [
        (cmd "p" "Toggle file browser (Explorer)" "workbench.action.toggleSidebarVisibility")
        (cmd "P" "Reveal file in Explorer" "workbench.files.action.showActiveFileInExplorer")
        (cmd "t" "Toggle terminal" "workbench.action.terminal.toggleTerminal")
        (cmd "T" "New terminal" "workbench.action.terminal.new")
        (menu "a" "+antigravity" antigravityBindings)
        (menu "j" "+jupyter" jupyterAppBindings)
        (cmd "x" "Extensions" "workbench.view.extensions")
        (cmd "m" "Markdown preview" "markdown.showPreview")
        (cmd "M" "Markdown preview to side" "markdown.showPreviewToSide")
      ])

      # --- `SPC p`: +project ---
      (menu "p" "+project" [
        (cmd "f" "Find file in project" "workbench.action.quickOpen")
        (cmd "p" "Switch recent workspace/folder" "workbench.action.openRecent")
        (cmd "o" "Open folder" "workbench.action.files.openFolder")
        (cmd "s" "Search in project" "workbench.action.findInFiles")
        (cmd "/" "Search in project" "workbench.action.findInFiles")
        (cmd "r" "Replace in project" "workbench.action.replaceInFiles")
        (cmd "t" "Toggle file tree (Explorer)" "workbench.action.toggleSidebarVisibility")
        (cmd "k" "Close all project editors" "workbench.action.closeAllEditors")
        (cmd "d" "Dev Containers menu" "remote-containers.openFolder")
        (cmd "c" "Remote SSH connect" "opensshremotes.openEmptyWindow")
      ])

      # --- `SPC q`: +quit / session (`nix-dots` Emacs parity) ---
      (menu "q" "+quit" [
        (cmd "q" "Quit VS Code" "workbench.action.quit")
        (cmd "f" "Close window" "workbench.action.closeWindow")
        (cmd "r" "Reload window" "workbench.action.reloadWindow")
        (cmd "n" "New window" "workbench.action.newWindow")
      ])

      # --- `SPC s`: +search ---
      (menu "s" "+search" [
        (cmd "s" "Search in buffer" "actions.find")
        (cmd "b" "Search in buffer" "actions.find")
        (cmd "r" "Replace in buffer" "editor.action.startFindReplaceAction")
        (cmd "p" "Search in project" "workbench.action.findInFiles")
        (cmd "R" "Replace in project" "workbench.action.replaceInFiles")
        (cmd "i" "Jump to symbol (imenu)" "workbench.action.gotoSymbol")
        (cmd "I" "Workspace symbols" "workbench.action.showAllSymbols")
        (cmd "o" "Focus outline" "outline.focus")
        (cmd "c" "Close find widget" "closeFindWidget")
      ])

      # --- `SPC t`: +toggle ---
      (menu "t" "+toggle" [
        (cmd "w" "Word wrap" "editor.action.toggleWordWrap")
        (cmd "W" "Render whitespace" "editor.action.toggleRenderWhitespace")
        (cmd "l" "Sticky scroll" "editor.action.toggleStickyScroll")
        (cmd "m" "Minimap" "editor.action.toggleMinimap")
        (cmd "z" "Zen mode" "workbench.action.toggleZenMode")
        (cmd "b" "Breadcrumbs" "breadcrumbs.toggle")
        (cmd "s" "Primary sidebar" "workbench.action.toggleSidebarVisibility")
        (cmd "p" "Bottom panel" "workbench.action.togglePanel")
        (cmd "t" "Integrated terminal" "workbench.action.terminal.toggleTerminal")
        (cmd "e" "Error Lens" "errorLens.toggle")
        (cmd "f" "Toggle fold" "editor.toggleFold")
        (cmd "F" "Fold all" "editor.foldAll")
        (cmd "u" "Unfold all" "editor.unfoldAll")
        (cmd "T" "Select color theme" "workbench.action.selectTheme")
      ])

      # --- `SPC T`: +test (Spacemacs alias to shared `testBindings`) ---
      (menu "T" "+test" testBindings)

      # --- `SPC w`: +window (Spacemacs + `nix-dots` Emacs parity) ---
      (menu "w" "+window" [
        (cmd "v" "Split vertical (right)" "workbench.action.splitEditorRight")
        (cmd "/" "Split vertical (right)" "workbench.action.splitEditorRight")
        (cmd "s" "Split horizontal (below)" "workbench.action.splitEditorDown")
        (cmd "-" "Split horizontal (below)" "workbench.action.splitEditorDown")
        (cmd "h" "Focus left window" "workbench.action.focusLeftGroup")
        (cmd "j" "Focus below window" "workbench.action.focusBelowGroup")
        (cmd "k" "Focus above window" "workbench.action.focusAboveGroup")
        (cmd "l" "Focus right window" "workbench.action.focusRightGroup")
        (cmd "H" "Move editor left" "workbench.action.moveEditorToLeftGroup")
        (cmd "J" "Move editor down" "workbench.action.moveEditorToBelowGroup")
        (cmd "K" "Move editor up" "workbench.action.moveEditorToAboveGroup")
        (cmd "L" "Move editor right" "workbench.action.moveEditorToRightGroup")
        (cmd "d" "Close window" "workbench.action.closeActiveEditor")
        (cmd "c" "Close window" "workbench.action.closeActiveEditor")
        (cmd "q" "Close window" "workbench.action.closeActiveEditor")
        (cmd "m" "Maximize (close others)" "workbench.action.closeEditorsInOtherGroups")
        (cmd "o" "Close other windows" "workbench.action.closeEditorsInOtherGroups")
        (cmd "=" "Balance window sizes" "workbench.action.evenEditorWidths")
        (cmd "w" "Cycle next window" "workbench.action.focusNextGroup")
        (cmd "p" "Toggle bottom panel" "workbench.action.togglePanel")
        (cmd "P" "Close bottom panel" "workbench.action.closePanel")
        (cmd "z" "Toggle Zen mode" "workbench.action.toggleZenMode")
      ])

      # --- `SPC z`: +zoom ---
      (menu "z" "+zoom" [
        (cmd "+" "Zoom in" "workbench.action.zoomIn")
        (cmd "=" "Zoom in" "workbench.action.zoomIn")
        (cmd "-" "Zoom out" "workbench.action.zoomOut")
        (cmd "0" "Reset zoom" "workbench.action.zoomReset")
        (cmd "z" "Toggle Zen mode" "workbench.action.toggleZenMode")
      ])
    ];

    # =========================================================================
    # 6. Python (Pylance + Nix-Managed Ruff) & Jupyter Notebooks
    # =========================================================================
    "python.languageServer" = "Pylance";
    "python.analysis.typeCheckingMode" = "standard";
    "python.analysis.autoImportCompletions" = true;
    "python.analysis.inlayHints.variableTypes" = true;
    "python.analysis.inlayHints.functionReturnTypes" = true;
    "python.testing.pytestEnabled" = true;
    "python.testing.unittestEnabled" = false;
    "python.terminal.activateEnvironment" = true;
    # Point Ruff at the Nix-managed binary so it never relies on an unpatched bundled wheel.
    "ruff.path" = ["${pkgs.ruff}/bin/ruff"];

    "[python]" = {
      "editor.defaultFormatter" = "charliermarsh.ruff";
      "editor.formatOnSave" = true;
      "editor.tabSize" = 4;
      "editor.codeActionsOnSave" = {
        "source.fixAll.ruff" = "explicit";
        "source.organizeImports.ruff" = "explicit";
      };
    };

    "jupyter.askForKernelRestart" = false;
    "jupyter.interactiveWindow.textEditor.executeSelection" = true;
    "notebook.lineNumbers" = "on";
    "notebook.output.scrolling" = true;
    "notebook.cellToolbarLocation" = {
      default = "right";
    };
    "notebook.formatOnSave.enabled" = true;
    "notebook.codeActionsOnSave" = {
      "notebook.source.fixAll.ruff" = "explicit";
      "notebook.source.organizeImports.ruff" = "explicit";
    };

    # =========================================================================
    # 7. Nix, Direnv, Git & Rootless Podman Dev Containers
    # =========================================================================
    "nix.enableLanguageServer" = true;
    "nix.serverPath" = "${pkgs.nil}/bin/nil";
    "nix.serverSettings" = {
      nil = {
        formatting.command = ["${pkgs.alejandra}/bin/alejandra"];
      };
    };
    "[nix]" = {
      "editor.defaultFormatter" = "jnoortheen.nix-ide";
      "editor.formatOnSave" = true;
    };

    "direnv.restart.automatic" = true;

    # Matches `modules/system/virtualization/podman.nix` (`podman` + `docker-compose` + `DOCKER_HOST`).
    "dev.containers.dockerPath" = "${pkgs.podman}/bin/podman";
    "dev.containers.dockerComposePath" = "${pkgs.docker-compose}/bin/docker-compose";

    "git.autofetch" = "all";
    "git.confirmSync" = false;
    "git.enableSmartCommit" = true;
    # Disable all GitLens default shortcuts (`Ctrl+Alt+G ...` / `Alt+...`), AI/MCP, and Pro nags.
    "gitlens.keymap" = "none";
    "gitlens.ai.enabled" = false;
    "gitlens.gitkraken.mcp.autoEnabled" = false;
    "gitlens.plusFeatures.enabled" = false;
    "gitlens.showWhatsNewAfterUpgrades" = false;
    "gitlens.codeLens.enabled" = false;
    "gitlens.statusBar.enabled" = false;
    "errorLens.enabledDiagnosticLevels" = [
      "error"
      "warning"
    ];

    # =========================================================================
    # 8. Editor, Terminal & UI Quality-of-Life Defaults
    # =========================================================================
    "editor.lineNumbers" = "relative";
    "editor.inlayHints.enabled" = "onUnlessPressed";
    "editor.fontLigatures" = true;
    "editor.stickyScroll.enabled" = true;
    "editor.bracketPairColorization.enabled" = true;
    "editor.guides.bracketPairs" = "active";
    "editor.smoothScrolling" = true;
    "editor.cursorSmoothCaretAnimation" = "on";
    "editor.renderWhitespace" = "boundary";
    "editor.rulers" = [88 120];
    "editor.tabSize" = 2;
    "editor.insertSpaces" = true;
    "editor.minimap.enabled" = false;
    "editor.scrollBeyondLastLine" = false;
    "files.trimTrailingWhitespace" = true;
    "files.insertFinalNewline" = true;
    "files.eol" = "\n";
    "workbench.startupEditor" = "none";
    "workbench.list.smoothScrolling" = true;
    "workbench.editor.enablePreview" = false;
    "window.titleBarStyle" = "custom";
    "window.menuBarVisibility" = "toggle";
    "terminal.integrated.defaultProfile.linux" = "zsh";
    "terminal.integrated.scrollback" = 10000;
    "terminal.integrated.smoothScrolling" = true;
    # Only let our explicit terminal/global commands bypass the shell; leave Ctrl+C/D/R/A/E/L/W for the shell.
    "terminal.integrated.commandsToSkipShell" = [
      "workbench.action.terminal.toggleTerminal"
      "workbench.action.terminal.copySelection"
      "workbench.action.terminal.paste"
      "workbench.action.showCommands"
      "antigravity.startNewConversation"
      "workbench.action.zoomIn"
      "workbench.action.zoomOut"
      "workbench.action.zoomReset"
    ];
    "security.workspace.trust.untrustedFiles" = "prompt";
  }
  // stylixColorCustomizations
