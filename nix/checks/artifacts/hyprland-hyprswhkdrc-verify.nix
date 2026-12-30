# Pillar 2: Offline `hyprswhkd --check --strict-warnings` verifier for both hosts' generated
# `hyprswhkd/hyprswhkdrc` AND a full 1-1 baskerville/sxhkd v0.6.3 parity fixture.
# Uses `buildPlugin = false; buildProxy = true` so checking does NOT pull Hyprland GUI closures.
{
  inputs,
  pkgs,
  aevoraHm,
  zephyrusHm,
}: let
  system = pkgs.stdenv.hostPlatform.system;
  hyprlandPkgs = inputs.hyprland.inputs.nixpkgs.legacyPackages.${system};
  hyprswhkdCli = hyprlandPkgs.callPackage ../../../modules/home/hypr/hyprswhkd {
    hyprland = inputs.hyprland.packages.${system}.hyprland;
    buildPlugin = false;
    buildProxy = true;
  };

  aevoraHyprswhkdrc = pkgs.writeText "aevora-hyprswhkdrc" (
    builtins.unsafeDiscardStringContext aevoraHm.xdg.configFile."hyprswhkd/hyprswhkdrc".text
  );
  zephyrusHyprswhkdrc = pkgs.writeText "zephyrus-hyprswhkdrc" (
    builtins.unsafeDiscardStringContext zephyrusHm.xdg.configFile."hyprswhkd/hyprswhkdrc".text
  );

  extractBindKeys = hm:
    map (b: builtins.unsafeDiscardStringContext (builtins.head b._args)) hm.wayland.windowManager.hyprland.settings.bind;
  aevoraBindKeysJson = pkgs.writeText "aevora-hypr-bind-keys.json" (builtins.toJSON (extractBindKeys aevoraHm));
  zephyrusBindKeysJson = pkgs.writeText "zephyrus-hypr-bind-keys.json" (builtins.toJSON (extractBindKeys zephyrusHm));

  parityFixture = pkgs.writeText "hyprswhkd-parity-fixture.rc" ''
    # 1-1 baskerville/sxhkd v0.6.3 parity fixture
    XF86Audio{Prev,Next}
        mpc -q {prev,next}

    @XF86LaunchA
        echo release-only

    ~super + x
        echo replay-event

    any + Print
        echo any-mod

    super + {_,shift + }{h,j,k,l}
        echo {focus,swap} {west,south,north,east}

    {_,shift + ,super + }XF86MonBrightness{Down,Up}
        echo {-1,-10,min,+1,+10,max}

    super + o ; {e,w,m}
        echo {emacs,web,mail}

    super + r : {Left,Down,Up,Right}
        ;echo sync-resize {l,d,u,r}

    super + alt + p
        echo cycle {true,false}

    super + {0-9}
        echo ws-{0-9}

    super + {button1,button3,button4,button5,button8,button24}
        echo btn-{1,3,4,5,8,24}

    super + ctrl + alt + {Left,Down,Up,Right}
      n=10; \
      { d1=left;   \
      , d1=bottom; \
      , d1=top;    \
      , d1=right;  \
      } \
      echo $d1 $n
  '';
in
  pkgs.runCommandLocal "check-hyprland-hyprswhkdrc-verify" {
    nativeBuildInputs = [hyprswhkdCli pkgs.jq];
  } ''
    set -euo pipefail
    export XKB_CONFIG_ROOT="${pkgs.xkeyboard_config}/share/X11/xkb"

    hyprswhkd -v | grep -qx '0.6.3'
    hyprswhkd -h | grep -q 'hyprswhkd \[-h|-v|-m COUNT|-t TIMEOUT|-c CONFIG_FILE|-r REDIR_FILE|-s STATUS_FIFO|-a ABORT_KEYSYM\]'

    hyprswhkd --check --strict-warnings --dump-json -c "${aevoraHyprswhkdrc}" > "$TMPDIR/aevora.json"
    hyprswhkd --check --strict-warnings --dump-json -c "${zephyrusHyprswhkdrc}" > "$TMPDIR/zephyrus.json"
    hyprswhkd --check --strict-warnings --dump-json -c "${parityFixture}" > "$TMPDIR/parity.json"

    jq -e '.errors == 0 and .warnings == 0 and .count == 36' "$TMPDIR/aevora.json" >/dev/null
    jq -e '.errors == 0 and .warnings == 0 and .count == 36' "$TMPDIR/zephyrus.json" >/dev/null
    jq -e '.errors == 0 and .warnings == 0 and .count == 48' "$TMPDIR/parity.json" >/dev/null
    jq -e '.hotkeys[] | select(.chain == "super + r : Left" and .sync == true and .command == "echo sync-resize l")' "$TMPDIR/parity.json" >/dev/null
    jq -e '.hotkeys[] | select(.chain == "shift + XF86MonBrightnessDown" and .command == "echo -10")' "$TMPDIR/parity.json" >/dev/null

    # Spot-check the 36 user/launcher/chord bindings in unified `binds.nix` and ensure any `hyprctl eval` uses pure fast-path single quotes.
    for f in "$TMPDIR/aevora.json" "$TMPDIR/zephyrus.json"; do
      jq -e '.hotkeys[] | select(.chain == "super + Return" and (.command | contains("runapp --slice=app.slice -- kitty")))' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + d" and .command == "noctalia msg panel-toggle launcher")' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + x" and .command == "noctalia msg panel-toggle session")' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + slash" and .command == "noctalia msg panel-toggle nixdots/keybinds:panel")' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + shift + s" and .command == "screenshot -r")' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + shift + Return" and .command == "pypr-toggle term")' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + p ; t" and .command == "pypr-toggle term")' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + p ; l" and .command == "pypr-toggle tuifm")' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + g ; e" and (.command | contains("emacsclient")))' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + t ; h" and (.command | contains("kitty -e herdr")))' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + shift + l ; period" and (.command | contains("hypr-command-launcher")))' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + shift + l ; shift + period" and .command == "noctalia msg panel-toggle launcher /emo")' "$f" >/dev/null
      jq -e '.hotkeys[] | select(.chain == "super + m ; x" and .command == "noctalia msg session lock-and-suspend")' "$f" >/dev/null
      jq -e '[.hotkeys[] | select(.command | startswith("hyprctl eval ")) | select((.command | test("^hyprctl eval \u0027[^\u0027]+\u0027$")) | not)] | length == 0' "$f" >/dev/null
    done

    check_no_collisions() {
      local hypr_json="$1"
      local rc_json="$2"
      jq -n --slurpfile hypr "$hypr_json" --slurpfile test "$rc_json" '
        def parse_chord:
          ascii_downcase
          | gsub("[@~]"; "")
          | gsub("\\s+"; "")
          | gsub("mouse:272"; "button1")
          | gsub("mouse:274"; "button2")
          | gsub("mouse:273"; "button3")
          | gsub("mouse_up"; "button4")
          | gsub("mouse_down"; "button5")
          | split("+")
          | map(
              if . == "control" then "ctrl"
              elif . == "mod1" then "alt"
              elif . == "mod4" then "super"
              else .
              end
            )
          | {
              has_any: (index("any") != null),
              key: (last // ""),
              mods: (.[0:-1] | map(select(. != "any")) | unique | sort)
            };
        def collides($a; $b):
          ($a.key != "" and $a.key == $b.key)
          and (
            if $a.has_any then ($a.mods | all(. as $m | ($b.mods | index($m)) != null))
            elif $b.has_any then ($b.mods | all(. as $m | ($a.mods | index($m)) != null))
            else $a.mods == $b.mods
            end
          );
        ($hypr[0] | map(parse_chord)) as $h
        | ($test[0].hotkeys | map(.chain | split(" ; ")[0] | split(" : ")[0] | {raw: ., parsed: parse_chord})) as $t
        | ($t | map(select(.parsed as $p | any($h[]; collides($p; .)))) | map(.raw) | unique) as $overlap
        | if ($overlap | length) == 0 then true else error("Collision with Hyprland binds: \($overlap)") end
      ' >/dev/null
    }

    check_no_collisions "${aevoraBindKeysJson}" "$TMPDIR/aevora.json"
    check_no_collisions "${zephyrusBindKeysJson}" "$TMPDIR/zephyrus.json"

    jq -s '{aevora: .[0], zephyrus: .[1], parityCount: .[2].count}' "$TMPDIR/aevora.json" "$TMPDIR/zephyrus.json" "$TMPDIR/parity.json" > "$out"
  ''
