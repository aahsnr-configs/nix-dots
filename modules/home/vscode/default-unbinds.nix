# Pure Nix partition of Microsoft's official VS Code Linux default keybindings
# (`defaults-linux.json`, exported from `microsoft/vscode-docs/build/keybindings/doc.keybindings.linux.json`).
#
# Every non-empty default entry is either:
# 1. Explicitly preserved in `preservedDefaults` (bare hardware typing/widget primitives only), OR
# 2. Deterministically converted to `{ key = ...; command = "-..."; }` in `coreUnbinds`.
#
# Refreshing `defaults-linux.json` on future VS Code major bumps:
#   code --export-default-keybindings /tmp/vscode-kb
#   (or fetch `https://raw.githubusercontent.com/microsoft/vscode-docs/main/build/keybindings/doc.keybindings.linux.json`)
#   and strip trailing comments into a pure JSON array at `modules/home/vscode/defaults-linux.json`.
{lib}: let
  rawDefaults = builtins.filter (e: (e.command or "") != "") (
    builtins.fromJSON (builtins.readFile ./defaults-linux.json)
  );

  # Bare hardware keys allowed to remain active ONLY for typing/widget primitives.
  # Every modifier (`ctrl+`, `alt+`, `meta+`), function key (`f1`-`f12`), chord,
  # browser key, `insert`, `shift+insert`, `shift+delete`, and single-letter default is stripped.
  preservedHardwareKeys = [
    "backspace"
    "shift+backspace"
    "delete"
    "enter"
    "shift+enter"
    "tab"
    "shift+tab"
    "escape"
    "shift+escape"
    "up"
    "down"
    "left"
    "right"
    "shift+up"
    "shift+down"
    "shift+left"
    "shift+right"
    "home"
    "end"
    "shift+home"
    "shift+end"
    "pageup"
    "pagedown"
    "shift+pageup"
    "shift+pagedown"
  ];

  # Checkbox-only `space` defaults that never collide with our Spacemacs `SPC` leader.
  preservedSpaceCommands = [
    "quickInput.toggleCheckbox"
    "refactorPreview.toggleCheckedState"
    "toggleSectionCodeAction"
  ];

  # Bare-key Notebook navigation/paging primitives preserved so arrow keys and
  # PageUp/PageDown still move across cells while Vim owns edit/execute/delete/escape.
  preservedNotebookBareCommands = [
    "notebook.focusPreviousEditor"
    "notebook.focusNextEditor"
    "notebook.cell.nullAction"
    "notebook.cell.cursorPageUp"
    "notebook.cell.cursorPageDown"
    "notebook.cell.cursorPageUpSelect"
    "notebook.cell.cursorPageDownSelect"
    "notebook.fold"
    "notebook.unfold"
  ];

  # Subsystems stripped even on bare hardware keys so our clean-slate Vim + Spacemacs
  # layer (and zero built-in AI/chat policy) owns them 100%.
  # Note: `interactive.` is intentionally NOT stripped so Jupyter Interactive Window
  # execute (`Enter`/`Shift+Enter`) and history (`Up`/`Down`) keep working.
  strippedBarePrefixes = [
    "notebook."
    "chat."
    "chatEditor."
    "inlineChat"
    "agents"
    "agentSession."
    "sessions."
    "sessionsViewPane."
    "workbench.action.chat."
    "workbench.edit.chat."
  ];

  strippedBareCommands = [
    "deleteFile"
    "moveFileToTrash"
    "renameFile"
    "workbench.action.terminal.killActiveTab"
  ];

  isPreservedPrimitive = entry: let
    k = entry.key;
    c = entry.command;
    isStripped =
      !(builtins.elem c preservedNotebookBareCommands)
      && (
        builtins.elem c strippedBareCommands
        || builtins.any (p: lib.hasPrefix p c) strippedBarePrefixes
      );
  in
    if k == "space"
    then builtins.elem c preservedSpaceCommands
    else builtins.elem k preservedHardwareKeys && !isStripped;

  partitioned = lib.lists.partition isPreservedPrimitive rawDefaults;
  preservedDefaults = partitioned.right;
  strippedDefaults = partitioned.wrong;

  # Deduplicate by (key, command) while preserving deterministic order.
  dedupEntries = entries:
    (builtins.foldl' (
        acc: entry: let
          sig = "${entry.key}\t${entry.command}";
        in
          if acc.seen ? ${sig}
          then acc
          else {
            seen = acc.seen // {${sig} = true;};
            list =
              acc.list
              ++ [
                {
                  inherit (entry) key;
                  command = "-${entry.command}";
                }
              ];
          }
      ) {
        seen = {};
        list = [];
      }
      entries)
    .list;
in {
  inherit rawDefaults preservedDefaults;
  coreUnbinds = dedupEntries strippedDefaults;
}
