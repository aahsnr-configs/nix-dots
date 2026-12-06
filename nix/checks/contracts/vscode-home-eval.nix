# Pure evaluation suite for the declarative VS Code Home Manager module.
# Imported by `checks.x86_64-linux.eval-vscode-home` (pure) and runnable via `nix eval`.
{flake}: let
  inherit (flake.inputs) home-manager nixpkgs;
  inherit (nixpkgs) lib;
  system = "x86_64-linux";
  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
  };

  evalHm = extraModules:
    home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      extraSpecialArgs = {
        inherit (flake) inputs;
        self = flake;
      };
      modules =
        [
          ../../../modules/home/vscode
          {
            home = {
              username = "ahsan";
              homeDirectory = "/home/ahsan";
              stateVersion = "27.05";
            };
          }
        ]
        ++ extraModules;
    };

  defaultCfg = (evalHm []).config;
  disabledCfg = (evalHm [{nixDots.vscode.enable = false;}]).config;

  failedAssertions = cfg:
    map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);

  vsProfile = defaultCfg.programs.vscode.profiles.default;
  inherit (vsProfile) keybindings;
  settings = vsProfile.userSettings;
  extIds = map (e: lib.toLower (e.vscodeExtUniqueId or e.pname or e.name)) vsProfile.extensions;
  hasExt = id: builtins.elem (lib.toLower id) extIds;
  hasKey = key: command:
    builtins.any (kb: (kb.key or "") == key && (kb.command or "") == command) keybindings;

  # 100% Default Unbind Coverage Proof against pinned `defaults-linux.json`:
  # Every non-empty entry in Microsoft's official Linux default keybindings is either
  # explicitly in `preservedDefaults` (bare hardware typing/widget keys) OR has an
  # exact `{ key; command = "-${command}"; }` unbind in `keybindings`.
  defaultUnbinds = import ../../../modules/home/vscode/default-unbinds.nix {inherit lib;};
  preservedSigs = builtins.listToAttrs (
    map (e: {
      name = "${e.key}\t${e.command}";
      value = true;
    })
    defaultUnbinds.preservedDefaults
  );
  activeUnbindSigs = builtins.listToAttrs (
    map (kb: {
      name = "${kb.key}\t${lib.removePrefix "-" kb.command}";
      value = true;
    }) (builtins.filter (kb: lib.hasPrefix "-" (kb.command or "")) keybindings)
  );
  missingCoreUnbinds =
    builtins.filter (
      e: let
        sig = "${e.key}\t${e.command}";
      in
        !(preservedSigs ? ${sig}) && !(activeUnbindSigs ? ${sig})
    )
    defaultUnbinds.rawDefaults;

  # Verify NO modifier (`ctrl+`, `alt+`, `meta+`) or function key (`f1`-`f12`) slipped into preserved defaults.
  leakedModifierPrimitives =
    builtins.filter (
      e:
        lib.hasInfix "ctrl+" e.key
        || lib.hasInfix "alt+" e.key
        || lib.hasInfix "meta+" e.key
        || builtins.match ".*(^|[+ ])f[0-9]+.*" e.key != null
    )
    defaultUnbinds.preservedDefaults;

  # Verify clean-slate ordering: ALL `-command` unbinds strictly precede ALL positive rules.
  firstPositiveIdx =
    lib.lists.findFirstIndex (kb: !(lib.hasPrefix "-" (kb.command or ""))) (builtins.length keybindings) keybindings;
  unbindsAfterPositive = builtins.filter (kb: lib.hasPrefix "-" (kb.command or "")) (
    lib.lists.drop firstPositiveIdx keybindings
  );

  # Generic chord-prefix conflict prover for any `when` context selector.
  chordConflictsFor = whenNeedle: let
    ctxBindings =
      builtins.filter (
        kb:
          !(lib.hasPrefix "-" (kb.command or ""))
          && lib.isString (kb.when or null)
          && lib.hasInfix whenNeedle kb.when
      )
      keybindings;
    keys = map (kb: kb.key) ctxBindings;
    singleKeys = builtins.filter (k: !(lib.hasInfix " " k)) keys;
    chordPrefixes = map (k: builtins.head (lib.splitString " " k)) (
      builtins.filter (k: lib.hasInfix " " k) keys
    );
  in
    builtins.filter (p: builtins.elem p singleKeys) chordPrefixes;

  nbCmdChordConflicts = chordConflictsFor "notebookEditorFocused && !inputFocus";
  explorerChordConflicts = chordConflictsFor "filesExplorerFocus && !inputFocus";
  listChordConflicts = chordConflictsFor "listFocus && !inputFocus && !notebookEditorFocused && !filesExplorerFocus";

  whichKeyTopKeys = map (entry: entry.key) settings."whichkey.bindings";
  hasWhichKey = k: builtins.elem k whichKeyTopKeys;
  # Verify no duplicate top-level keys inside `whichkey.bindings`.
  uniqueWhichKeyTopKeys = lib.lists.unique whichKeyTopKeys;

  collectWhichKeyCommands = entries:
    lib.concatMap (
      entry:
        if (entry.type or "") == "bindings"
        then collectWhichKeyCommands (entry.bindings or [])
        else lib.optional (entry ? command) entry.command
    )
    entries;
  whichKeyCommands = collectWhichKeyCommands settings."whichkey.bindings";

  argvSettings = defaultCfg.programs.vscode.argvSettings;
in
  # Zero Home Manager assertion failures for both enabled and disabled states.
  assert failedAssertions defaultCfg == [];
  assert failedAssertions disabledCfg == [];
  # Feature gate cleanly disables VS Code and argvSettings when turned off.
  assert defaultCfg.programs.vscode.enable;
  assert !disabledCfg.programs.vscode.enable;
  assert disabledCfg.programs.vscode.argvSettings == {};
  # Strict declarative extensions & update checks disabled.
  assert defaultCfg.programs.vscode.mutableExtensionsDir == false;
  assert vsProfile.enableUpdateCheck == false;
  assert vsProfile.enableExtensionUpdateCheck == false;
  # Zero telemetry & experiments invariants.
  # (`update.mode = "none"` and `extensions.autoCheckUpdates = false` are injected by Home Manager
  # via `enableUpdateCheck = false` / `enableExtensionUpdateCheck = false` above.)
  assert settings."telemetry.telemetryLevel" == "off";
  assert settings."telemetry.feedback.enabled" == false;
  assert settings."workbench.enableExperiments" == false;
  assert settings."workbench.settings.enableNaturalLanguageSearch" == false;
  assert settings."python.experiments.enabled" == false;
  assert settings."jupyter.experiments.enabled" == false;
  assert settings."antigravity.enableTelemetry" == false;
  assert !(settings ? "redhat.telemetry.enabled");
  assert argvSettings.enable-crash-reporter == false;
  assert argvSettings.password-store == "gnome-libsecret";
  # Complete Copilot, built-in VS Code AI, and GitLens AI/MCP disablement invariants.
  assert settings."chat.disableAIFeatures" == true;
  assert settings."chat.commandCenter.enabled" == false;
  assert settings."chat.agent.enabled" == false;
  assert settings."chat.autopilot.enabled" == false;
  assert settings."git.addAICoAuthor" == "off";
  assert !(settings ? "github.copilot.enable");
  assert settings."gitlens.ai.enabled" == false;
  assert settings."gitlens.gitkraken.mcp.autoEnabled" == false;
  assert settings."gitlens.plusFeatures.enabled" == false;
  # Guard against the Antigravity inline-diff 1s auto-revert conflict with `afterDelay`.
  assert settings."antigravity.enableInlineDiff" == true;
  assert settings."files.autoSave" != "afterDelay";
  # Core extensions resolve cleanly (Antigravity, Python/Pylance/Ruff, Jupyter, Vim, Which-Key, Nix, Podman).
  assert hasExt "google.google-antigravity";
  assert hasExt "vscodevim.vim";
  assert hasExt "vspacecode.whichkey";
  assert hasExt "ms-python.python";
  assert hasExt "ms-python.vscode-pylance";
  assert hasExt "ms-python.debugpy";
  assert hasExt "charliermarsh.ruff";
  assert hasExt "ms-toolsai.jupyter";
  assert hasExt "ms-toolsai.datawrangler";
  assert hasExt "jnoortheen.nix-ide";
  assert hasExt "mkhl.direnv";
  assert hasExt "erancihan.vscode-git-graph";
  assert hasExt "ms-vscode-remote.remote-containers";
  # No LaTeX Workshop, jupyter-keymap, or abandoned mhutchie.git-graph installed.
  assert !(hasExt "james-yu.latex-workshop");
  assert !(hasExt "ms-toolsai.jupyter-keymap");
  assert !(hasExt "mhutchie.git-graph");
  # Python, Nix, GitLens keymap disablement, and Podman Dev Containers invariants.
  assert settings."python.languageServer" == "Pylance";
  assert settings."[python]"."editor.tabSize" == 4;
  assert !(settings ? "nix.formatterPath");
  assert settings."gitlens.keymap" == "none";
  assert settings."dev.containers.dockerPath" == "podman";
  assert settings."dev.containers.dockerComposePath" == "docker-compose";
  assert !(builtins.elem "editor.action.toggleInlayHints" whichKeyCommands);
  assert builtins.elem "jupyter.execSelectionInteractive" whichKeyCommands;
  assert builtins.elem "antigravity.startNewConversation" settings."terminal.integrated.commandsToSkipShell";
  assert !(settings."vim.handleKeys" ? "<C-S-l>");
  # 100% default-unbind completeness, zero leaked modifiers, and strict unbind-before-positive ordering.
  assert missingCoreUnbinds == [];
  assert leakedModifierPrimitives == [];
  assert unbindsAfterPositive == [];
  # Representative core & extension unbind invariants.
  assert hasKey "ctrl+s" "-workbench.action.files.save";
  assert hasKey "ctrl+p" "-workbench.action.quickOpen";
  assert hasKey "ctrl+shift+p" "-workbench.action.showCommands";
  assert hasKey "ctrl+f" "-actions.find";
  assert hasKey "ctrl+b" "-workbench.action.toggleSidebarVisibility";
  assert hasKey "ctrl+j" "-workbench.action.togglePanel";
  assert hasKey "f5" "-workbench.action.debug.start";
  assert hasKey "f12" "-editor.action.revealDefinition";
  assert hasKey "y" "-notebook.cell.changeToCode";
  assert hasKey "m" "-notebook.cell.changeToMarkdown";
  assert hasKey "escape" "-notebook.cell.quitEdit";
  assert hasKey "ctrl+l" "-notebook.centerActiveCell";
  assert hasKey "ctrl+enter" "-jupyter.runcurrentcell";
  assert hasKey "shift+enter" "-python.execSelectionInTerminal";
  assert hasKey "ctrl+b" "-markdown.extension.editing.toggleBold";
  assert hasKey "ctrl+i" "-markdown.extension.editing.toggleItalic";
  # Zero chord-prefix collisions across Notebook Command Mode, Explorer, and Tree/List views.
  assert nbCmdChordConflicts == [];
  assert explorerChordConflicts == [];
  assert listChordConflicts == [];
  # Emacs universal & popup controls (`M-x`, `C-g`, `C-n`/`C-p`, zoom, terminal clipboard).
  assert hasKey "alt+x" "workbench.action.showCommands";
  assert hasKey "ctrl+g" "workbench.action.closeQuickOpen";
  assert hasKey "ctrl+g" "hideSuggestWidget";
  assert hasKey "ctrl+g" "closeFindWidget";
  assert hasKey "ctrl+n" "quickInput.next";
  assert hasKey "ctrl+p" "quickInput.previous";
  assert hasKey "ctrl+n" "selectNextSuggestion";
  assert hasKey "ctrl+p" "selectPrevSuggestion";
  assert hasKey "ctrl+=" "workbench.action.zoomIn";
  assert hasKey "ctrl+-" "workbench.action.zoomOut";
  assert hasKey "ctrl+0" "workbench.action.zoomReset";
  assert hasKey "ctrl+shift+c" "workbench.action.terminal.copySelection";
  assert hasKey "ctrl+shift+v" "workbench.action.terminal.paste";
  # Pure Vim Jupyter Notebook invariants.
  assert hasKey "escape" "notebook.cell.quitEdit";
  assert hasKey "i" "notebook.cell.edit";
  assert hasKey "a" "notebook.cell.edit";
  assert hasKey "enter" "notebook.cell.edit";
  assert hasKey "m" "notebook.cell.changeToMarkdown";
  assert hasKey "c" "notebook.cell.changeToCode";
  assert hasKey "d d" "notebook.cell.cut";
  assert hasKey "y y" "notebook.cell.copy";
  assert hasKey "o" "runCommands";
  assert hasKey "g o" "runCommands";
  assert hasKey "z c" "notebook.cell.collapseCellInput";
  assert hasKey "z o" "notebook.cell.expandCellInput";
  assert hasKey "z z" "notebook.centerActiveCell";
  assert hasKey "r r" "notebook.cell.execute";
  assert hasKey "ctrl+enter" "notebook.cell.execute";
  assert hasKey "shift+enter" "notebook.cell.executeAndSelectBelow";
  # Complete mnemonic `nix-dots` Emacs + Spacemacs `SPC` tree & zero-lag VSCodeVim invariants.
  assert settings."vim.leader" == "<space>";
  assert settings."vim.easymotion" == false;
  assert settings."vim.sneak" == true;
  assert hasKey "space" "whichkey.show";
  assert hasKey "j" "list.focusDown";
  assert hasKey "ctrl+shift+t" "workbench.action.terminal.toggleTerminal";
  assert hasKey "ctrl+l" "antigravity.toggleChatFocus";
  assert builtins.length uniqueWhichKeyTopKeys == builtins.length whichKeyTopKeys;
  assert builtins.all hasWhichKey [
    " "
    "\t"
    "'"
    ";"
    ":"
    "."
    "/"
    ","
    "0"
    "1"
    "2"
    "3"
    "4"
    "a"
    "b"
    "c"
    "d"
    "e"
    "f"
    "g"
    "h"
    "j"
    "m"
    "o"
    "p"
    "q"
    "s"
    "t"
    "T"
    "w"
    "z"
  ];
  # Native Wayland, rootless Podman, and Nix-managed Antigravity CLI (`~/.gemini/bin/agy`) guards.
  assert defaultCfg.home.file ? ".gemini/bin/agy";
  assert !(disabledCfg.home.file ? ".gemini/bin/agy");
  assert defaultCfg.home.sessionVariables.NIXOS_OZONE_WL == "1";
  assert defaultCfg.home.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.systemd.user.sessionVariables.NIXOS_OZONE_WL == "1";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.systemd.user.sessionVariables.DOCKER_HOST == "unix://$XDG_RUNTIME_DIR/podman/podman.sock"; true
