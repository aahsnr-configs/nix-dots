# Hand-curated keybinding catalog for the custom Noctalia v5 dashboard (`nixdots/keybinds`).
# Mirrors every binding in `modules/home/hypr/binds.nix` (141 native Hyprland + 36 `hyprswhkd` binds)
# plus a compact summary of `modules/home/hypr/workspaces.nix`.
# Edit descriptions, icons, flags, or categories freely — changes apply on next rebuild.
let
  mk = source: flags: keys: desc: {inherit keys desc source flags;};
  hypr = mk "hypr" [];
  hyprFlags = flags: mk "hypr" flags;
  submap = mk "hypr" ["submap"];
  hyprswhkd = mk "hyprswhkd" [];
  chord = mk "hyprswhkd" ["chord"];
in {
  version = 1;
  categories = [
    {
      id = "wm";
      tab = "WM";
      title = "Window & Compositor";
      icon = "app-window";
      prefix = "";
      bindings = [
        (hypr ["Super" "Q"] "Close active window")
        (hypr ["Super" "Space"] "Toggle floating window")
        (hypr ["Super" "Shift" "Space"] "Toggle maximized window")
        (hypr ["Super" "BackSpace"] "Toggle pseudotile mode")
        (hypr ["Super" "F"] "Fit active column (Papyrus) / maximize")
        (hypr ["Super" "Shift" "F"] "Toggle fullscreen")
        (hypr ["Super" "Z"] "Zoom cursor in (+0.5x)")
        (hypr ["Super" "Shift" "Z"] "Reset cursor zoom (1.0x)")
        (hypr ["Super" "Shift" "R"] "Reload Hyprland config")
        (hyprFlags ["mouse"] ["Super" "LMB"] "Drag window")
        (hyprFlags ["mouse"] ["Super" "RMB"] "Resize window")
      ];
    }
    {
      id = "navigation";
      tab = "Nav";
      title = "Navigation, Special WS & Wheel";
      icon = "arrows-move";
      prefix = "";
      bindings = [
        (hypr ["Super" "Left"] "Focus window left")
        (hypr ["Super" "Right"] "Focus window right")
        (hypr ["Super" "Up"] "Scroll / focus window up")
        (hypr ["Super" "Down"] "Scroll / focus window down")
        (hypr ["Super" "Shift" "Left"] "Move window left")
        (hypr ["Super" "Shift" "Right"] "Move window right")
        (hypr ["Super" "Shift" "Up"] "Move window up")
        (hypr ["Super" "Shift" "Down"] "Move window down")
        (hyprFlags ["repeat"] ["Super" "Ctrl" "Left"] "Resize window left")
        (hyprFlags ["repeat"] ["Super" "Ctrl" "Right"] "Resize window right")
        (hyprFlags ["repeat"] ["Super" "Ctrl" "Up"] "Resize window up")
        (hyprFlags ["repeat"] ["Super" "Ctrl" "Down"] "Resize window down")
        (hypr ["Super" "S"] "Toggle special workspace")
        (hypr ["Super" "Alt" "S"] "Move window to special workspace")
        (hypr ["Super" "-"] "Minimize window to special:minimized")
        (hypr ["Super" "="] "Toggle minimized workspace")
        (hyprFlags ["mouse"] ["Super" "Scroll ↓"] "Focus next occupied workspace")
        (hyprFlags ["mouse"] ["Super" "Scroll ↑"] "Focus previous occupied workspace")
        (hyprFlags ["mouse"] ["Super" "Shift" "Scroll ↓"] "Scale workspace out (-0.05)")
        (hyprFlags ["mouse"] ["Super" "Shift" "Scroll ↑"] "Scale workspace in (+0.05)")
      ];
    }
    {
      id = "workspaces";
      tab = "WS";
      title = "Workspaces";
      icon = "layout-board";
      prefix = "";
      bindings = [
        (hypr ["Super" "1–9 / 0"] "Switch to workspace 1–9 or 10")
        (hypr ["Super" "Shift" "1–9 / 0"] "Move window to workspace 1–9 or 10")
        (hypr ["Super" "["] "Previous workspace")
        (hypr ["Super" "]"] "Next workspace (or new empty)")
        (hypr ["Super" "Shift" "["] "Send window to previous workspace")
        (hypr ["Super" "Shift" "]"] "Send window to next workspace")
        (hypr ["Ctrl" "Alt" "Up / Down"] "Step workspace prev / next")
        (hypr ["Ctrl" "Alt" "Shift" "Up / Down"] "Send window prev / next workspace")
        (hypr ["Super" "PgUp / PgDn"] "Step workspace prev / next")
        (hypr ["Super" "Shift" "PgUp / PgDn"] "Send window prev / next workspace")
      ];
    }
    {
      id = "papyrus";
      tab = "Papyrus";
      title = "Papyrus & Leftscroll";
      icon = "columns";
      prefix = "";
      bindings = [
        (hypr ["Super" "C"] "Consume or expel window")
        (hypr ["Super" "Shift" "C"] "Cycle align (Papyrus) / center")
        (hypr ["Super" "R"] "Cycle width / grow column")
        (hypr ["Super" "Alt" "R"] "Cycle height / shrink column")
        (hypr ["Super" "V"] "Transpose split layout")
        (hypr ["Super" "I"] "Toggle scroll axis mode")
        (hypr ["Super" "J"] "Jump to window (labels / dmenu)")
        (hypr ["Super" "Tab"] "Toggle workspace overview")
        (hypr ["Super" "Shift" "Tab"] "Toggle all-workspaces overview grid")
        (hypr ["Super" ","] "Admit previous / consume window")
        (hypr ["Super" "."] "Expel window")
        (hypr ["Super" "Shift" ","] "Scale workspace down (-0.05)")
        (hypr ["Super" "Shift" "."] "Scale workspace up (+0.05)")
        (hypr ["Super" "Alt" "-"] "Scale content down (-0.05)")
        (hypr ["Super" "Alt" "="] "Scale content up (+0.05)")
        (hypr ["Super" "Alt" "0"] "Reset content scale")
        (hypr ["Super" "Alt" "T"] "Toggle tabbed group")
        (hypr ["Super" "Alt" "["] "Focus previous tab")
        (hypr ["Super" "Alt" "]"] "Focus next tab")
        (hypr ["Super" "Alt" "Up"] "Raise focus in tree")
        (hypr ["Super" "Alt" "Down"] "Lower focus in tree")
        (hypr ["Super" "Alt" "L"] "Toggle tab lock")
        (hypr ["Super" "Alt" "Q"] "Kill active group / window")
        (hypr ["Super" "Alt" "Space"] "Toggle tiled / floating focus layer")
        (hypr ["Super" "Alt" "Left"] "Move window left (nomode / once)")
        (hypr ["Super" "Alt" "Right"] "Move window right (nomode / once)")
      ];
    }
    {
      id = "papyrus_layout";
      tab = "Layout";
      title = "Papyrus Layout";
      icon = "layout-columns";
      prefix = "Super + W";
      bindings = [
        (submap ["V"] "Fit visible horizontally")
        (submap ["Shift" "V"] "Fit visible vertically")
        (submap ["E"] "Fit visible equal width")
        (submap ["Shift" "E"] "Fit all equal height")
        (submap ["A"] "Fit all horizontally")
        (submap ["Shift" "A"] "Fit all vertically")
        (submap ["X"] "Fit expand horizontally")
        (submap ["Shift" "X"] "Fit expand vertically")
        (submap ["R"] "Restore horizontal fit")
        (submap ["Shift" "R"] "Restore vertical fit")
        (submap ["H"] "Align horizontal beginning")
        (submap ["C"] "Align horizontal center")
        (submap ["Shift" "C"] "Align vertical center")
        (submap ["L"] "Align horizontal end")
        (submap ["K"] "Align vertical beginning")
        (submap ["J"] "Align vertical end")
        (submap ["D"] "Toggle scroll axis mode")
        (submap ["Z"] "Reset workspace scale")
        (submap ["Shift" "Z"] "Reset content scale")
        (submap ["M"] "Toggle full 1.0x size / maximize")
        (submap ["0"] "Reset alignment")
        (submap ["P"] "Toggle pin column")
        (submap ["Shift" "P"] "Pin column to end")
        (submap ["U"] "Unpin column")
        (submap ["T"] "Transpose split layout")
        (submap ["I"] "Inhibit scroll on column")
        (submap ["O"] "Promote column")
        (submap ["S"] "Save workspace layout slot 1")
        (submap ["G"] "Restore workspace layout slot 1")
        (submap ["W"] "Cycle layout (papyrus/tree/leftscroll)")
      ];
    }
    {
      id = "papyrus_bookmarks";
      tab = "Marks";
      title = "Papyrus Bookmarks";
      icon = "bookmark";
      prefix = "Super + B";
      bindings = [
        (submap ["M"] "Toggle trailmark on window")
        (submap ["N"] "Jump to next trailmark")
        (submap ["P"] "Jump to previous trailmark")
        (submap ["T"] "Create new trail")
        (submap ["]"] "Next trail")
        (submap ["["] "Previous trail")
        (submap ["D"] "Delete active trail")
        (submap ["S"] "Toggle window selection")
        (submap ["Shift" "S"] "Select all windows on workspace")
        (submap ["V"] "Move selected windows here")
        (submap ["X"] "Clear selection")
        (submap ["R"] "Previous in focus ring")
        (submap ["Shift" "R"] "Next in focus ring")
        (submap ["J"] "Jump to trailmark label")
        (submap ["W"] "Jump to workspace label")
        (submap ["F"] "Jump to floating window")
        (submap ["A"] "Fuzzy jump any window (dmenu)")
      ];
    }
    {
      id = "papyrus_groups";
      tab = "Groups";
      title = "Papyrus Groups & Tabs";
      icon = "folders";
      prefix = "Super + H";
      bindings = [
        (submap ["T"] "Make tabbed group")
        (submap ["Shift" "T"] "Toggle group tabbed state")
        (submap ["H"] "Toggle horizontal group")
        (submap ["V"] "Toggle vertical group")
        (submap ["O"] "Toggle opposite-axis group")
        (submap ["U"] "Untab group")
        (submap ["S"] "Flip group split orientation")
        (submap ["L"] "Toggle tab lock")
        (submap ["E"] "Toggle ephemeral group")
        (submap ["Q"] "Equalize active group")
        (submap ["Shift" "Q"] "Equalize workspace")
        (submap ["X"] "Expand group")
        (submap ["Shift" "X"] "Shrink group")
        (submap ["0"] "Reset group size to base")
        (submap ["K"] "Kill active group / window")
        (submap ["F"] "Toggle tiled / floating focus layer")
        (submap ["W"] "Warp cursor to active window")
        (submap ["A"] "Focus top node")
        (submap ["B"] "Focus bottom node")
        (submap ["Tab"] "Focus tab")
        (submap ["Shift" "Tab"] "Focus tab container node")
        (submap ["J"] "Jump to tab label")
        (submap ["1–9"] "Focus tab by index (1–9)")
      ];
    }
    {
      id = "launchers";
      tab = "Apps";
      title = "Launchers, Apps & Scratchpads";
      icon = "rocket";
      prefix = "";
      bindings = [
        (hyprswhkd ["Super" "D"] "Toggle Noctalia launcher")
        (hyprswhkd ["Super" "X"] "Toggle session menu")
        (hyprswhkd ["Super" "/"] "Toggle this keybindings dashboard")
        (hyprswhkd ["Super" "Return"] "Open Kitty terminal")
        (hyprswhkd ["Alt" "Print"] "Screenshot region")
        (hyprswhkd ["Ctrl" "Print"] "Screenshot full screen")
        (hyprswhkd ["Super" "Print"] "Screenshot active window")
        (hyprswhkd ["Super" "Shift" "S"] "Screenshot region")
        (hyprswhkd ["Super" "Shift" "Return"] "Toggle drop-down terminal")
        (hyprswhkd ["Super" "Ctrl" "B"] "Toggle Pyprland window expose")
        (chord ["Super" "P" ";" "T"] "Scratchpad: terminal")
        (chord ["Super" "P" ";" "N"] "Scratchpad: Luciole file manager")
        (chord ["Super" "P" ";" "Y"] "Scratchpad: Yazi")
        (chord ["Super" "G" ";" "B"] "Launch Brave browser")
        (chord ["Super" "G" ";" "F"] "Launch Luciole file manager")
        (chord ["Super" "G" ";" "E"] "Launch Emacs client")
        (chord ["Super" "T" ";" "Y"] "TUI: Yazi")
        (chord ["Super" "T" ";" "B"] "TUI: btop")
        (chord ["Super" "T" ";" "E"] "TUI: Neovim")
        (chord ["Super" "T" ";" "H"] "TUI: Herdr")
      ];
    }
    {
      id = "noctalia_media";
      tab = "System";
      title = "Noctalia Panels, System & Media";
      icon = "adjustments";
      prefix = "";
      bindings = [
        (chord ["Super" "Shift" "L" ";" "V"] "Clipboard history")
        (chord ["Super" "Shift" "L" ";" "W"] "Window switcher (/win)")
        (chord ["Super" "Shift" "L" ";" "."] "Run shell command (dmenu)")
        (chord ["Super" "Shift" "L" ";" "Shift" "."] "Emoji picker (/emo)")
        (chord ["Super" "N" ";" "C"] "Control center")
        (chord ["Super" "N" ";" ","] "Noctalia settings")
        (chord ["Super" "N" ";" "A"] "Calendar panel")
        (chord ["Super" "N" ";" "I"] "System monitor panel")
        (chord ["Super" "N" ";" "P"] "Notes panel")
        (chord ["Super" "M" ";" "I"] "Toggle caffeine")
        (chord ["Super" "M" ";" "W"] "Toggle Wi-Fi")
        (chord ["Super" "M" ";" "B"] "Toggle Bluetooth")
        (chord ["Super" "M" ";" "N"] "Toggle night light")
        (chord ["Super" "M" ";" "P"] "Cycle power profile")
        (chord ["Super" "M" ";" "K"] "Lock session")
        (chord ["Super" "M" ";" "X"] "Lock and suspend")
        (hyprFlags ["locked" "repeat"] ["Vol ↑"] "Increase volume")
        (hyprFlags ["locked" "repeat"] ["Vol ↓"] "Decrease volume")
        (hyprFlags ["locked"] ["Mute"] "Toggle speaker mute")
        (hyprFlags ["locked"] ["Mic Mute"] "Toggle microphone mute")
        (hyprFlags ["locked" "repeat"] ["Bright ↑"] "Increase brightness")
        (hyprFlags ["locked" "repeat"] ["Bright ↓"] "Decrease brightness")
      ];
    }
  ];
}
