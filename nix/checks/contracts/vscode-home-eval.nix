# Pure evaluation suite for the declarative VS Code Home Manager module.
# Imported by `checks.x86_64-linux.eval-vscode-home` (pure) and runnable via `nix eval`.
{flake}: let
  inherit (flake.inputs) home-manager nixpkgs;
  inherit (nixpkgs) lib;
  system = "x86_64-linux";
  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
    overlays = [
      flake.inputs.antigravity-flake.overlays.antigravity
      flake.inputs.antigravity-flake.overlays.antigravity-cli
    ];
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
  disabledCfg = (evalHm [{programs.vscode.enable = lib.mkForce false;}]).config;

  failedAssertions = cfg:
    map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);

  vsProfile = defaultCfg.programs.vscode.profiles.default;
  inherit (vsProfile) keybindings;
  settings = vsProfile.userSettings;
  extIds = map (e: lib.toLower (e.vscodeExtUniqueId or e.pname or e.name)) vsProfile.extensions;
  hasExt = id: builtins.elem (lib.toLower id) extIds;
  extById = id:
    lib.lists.findFirst
    (e: lib.toLower (e.vscodeExtUniqueId or e.pname or e.name) == lib.toLower id)
    null
    vsProfile.extensions;
  isPatchedExt = id: let
    ext = extById id;
  in
    ext != null && (ext.passthru.nixDotsPatched or false);
  hasKey = key: command:
    builtins.any (kb: (kb.key or "") == key && (kb.command or "") == command) keybindings;

  firstPositiveIdx =
    lib.lists.findFirstIndex (kb: !(lib.hasPrefix "-" (kb.command or ""))) (builtins.length keybindings) keybindings;
  unbindsAfterPositive = builtins.filter (kb: lib.hasPrefix "-" (kb.command or "")) (
    lib.lists.drop firstPositiveIdx keybindings
  );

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

  spaceTriggers = builtins.filter (kb: (kb.key or "") == "space" && (kb.command or "") == "whichkey.show") keybindings;
  whichKeyTopKeys = map (entry: entry.key) settings."whichkey.bindings";
  uniqueWhichKeyTopKeys = lib.lists.unique whichKeyTopKeys;
  argvSettings = defaultCfg.programs.vscode.argvSettings;
in
  assert failedAssertions defaultCfg == [];
  assert failedAssertions disabledCfg == [];
  assert defaultCfg.programs.vscode.enable;
  assert !disabledCfg.programs.vscode.enable;
  assert disabledCfg.programs.vscode.argvSettings == {};
  assert defaultCfg.programs.vscode.mutableExtensionsDir == false;
  assert vsProfile.enableUpdateCheck == false;
  assert vsProfile.enableExtensionUpdateCheck == false;
  # Zero telemetry, zero Copilot, and Antigravity inline-diff safety.
  assert settings."telemetry.telemetryLevel" == "off";
  assert settings."telemetry.feedback.enabled" == false;
  assert settings."workbench.enableExperiments" == false;
  assert settings."python.experiments.enabled" == false;
  assert settings."jupyter.experiments.enabled" == false;
  assert !(settings ? "antigravity.enableTelemetry");
  assert argvSettings.enable-crash-reporter == false;
  assert argvSettings.password-store == "gnome-libsecret";
  assert settings."chat.disableAIFeatures" == true;
  assert settings."chat.agent.enabled" == false;
  assert settings."chat.mcp.access" == "none";
  assert settings."extensions.allowed"."GitHub.copilot" == false;
  assert settings."extensions.allowed"."GitHub.copilot-chat" == false;
  assert settings."antigravity.enableInlineDiff" == true;
  assert settings."files.autoSave" != "afterDelay";
  # Native-binary marketplace extensions receive NixOS ELF/permission patches.
  assert isPatchedExt "ms-toolsai.jupyter";
  assert isPatchedExt "ms-python.debugpy";
  assert isPatchedExt "ms-python.vscode-pylance";
  assert isPatchedExt "ms-toolsai.datawrangler";
  # Extensions sourced exclusively from `inputs.nix-vscode-extensions`.
  assert hasExt "google.google-antigravity";
  assert hasExt "vscodevim.vim";
  assert hasExt "vspacecode.whichkey";
  assert hasExt "ms-python.python";
  assert hasExt "ms-python.vscode-pylance";
  assert hasExt "charliermarsh.ruff";
  assert hasExt "ms-toolsai.jupyter";
  assert hasExt "ms-toolsai.datawrangler";
  assert hasExt "jnoortheen.nix-ide";
  assert hasExt "mkhl.direnv";
  assert hasExt "mhutchie.git-graph";
  assert hasExt "ms-vscode-remote.remote-containers";
  assert !(hasExt "ms-toolsai.jupyter-keymap");
  assert !(hasExt "erancihan.vscode-git-graph");
  # Tool paths & keybinding invariants.
  assert lib.hasSuffix "/bin/podman" settings."dev.containers.dockerPath";
  assert lib.hasSuffix "/bin/docker-compose" settings."dev.containers.dockerComposePath";
  assert unbindsAfterPositive == [];
  assert chordConflictsFor "notebookEditorFocused && !inputFocus" == [];
  assert chordConflictsFor "filesExplorerFocus && !inputFocus" == [];
  assert chordConflictsFor "listFocus && !inputFocus && !notebookEditorFocused && !filesExplorerFocus" == [];
  assert builtins.length spaceTriggers == 4;
  assert builtins.all (kb: lib.hasInfix "!whichkeyActive" kb.when) spaceTriggers;
  assert hasKey "alt+x" "workbench.action.showCommands";
  assert hasKey "ctrl+l" "antigravity.toggleChatFocus";
  assert hasKey "escape" "notebook.cell.quitEdit";
  assert builtins.length uniqueWhichKeyTopKeys == builtins.length whichKeyTopKeys;
  # Antigravity CLI from `inputs.antigravity-flake` + sidecar cleanup + Wayland env vars.
  assert defaultCfg.home.file ? ".gemini/bin/agy";
  assert !(disabledCfg.home.file ? ".gemini/bin/agy");
  assert defaultCfg.home.activation ? vscodeCleanAgySidecar;
  assert !(disabledCfg.home.activation ? vscodeCleanAgySidecar);
  assert defaultCfg.home.sessionVariables.NIXOS_OZONE_WL == "1";
  assert defaultCfg.home.sessionVariables.DOCKER_HOST == "unix://$XDG_RUNTIME_DIR/podman/podman.sock";
  assert defaultCfg.systemd.user.sessionVariables.NIXOS_OZONE_WL == "1";
    pkgs.runCommandLocal "eval-vscode-home" {} ''
      echo "VSCODE_HOME_EVAL_OK" > "$out"
    ''
