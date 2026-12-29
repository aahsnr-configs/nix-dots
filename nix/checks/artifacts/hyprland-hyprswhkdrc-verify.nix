# Pillar 2: Offline `hyprswhkd --check --strict-warnings` verifier for both hosts' generated
# `hyprswhkd/hyprswhkdrc` AND a full 1-1 baskerville/sxhkd v0.6.3 parity fixture.
# Uses `buildPlugin = false; buildProxy = true` so checking does NOT pull Hyprland GUI closures.
{
  inputs,
  pkgs,
  aevoraHm,
  zephyrusHm,
}: let
  hyprswhkdCli = pkgs.callPackage ../../../modules/home/hypr/hyprswhkd {
    hyprland = inputs.hyprland.packages.${pkgs.stdenv.hostPlatform.system}.hyprland;
    buildPlugin = false;
    buildProxy = true;
  };

  aevoraHyprswhkdrc = pkgs.writeText "aevora-hyprswhkdrc" (
    builtins.unsafeDiscardStringContext aevoraHm.xdg.configFile."hyprswhkd/hyprswhkdrc".text
  );
  zephyrusHyprswhkdrc = pkgs.writeText "zephyrus-hyprswhkdrc" (
    builtins.unsafeDiscardStringContext zephyrusHm.xdg.configFile."hyprswhkd/hyprswhkdrc".text
  );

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

    jq -e '.errors == 0 and .warnings == 0' "$TMPDIR/aevora.json" >/dev/null
    jq -e '.errors == 0 and .warnings == 0' "$TMPDIR/zephyrus.json" >/dev/null
    jq -e '.errors == 0 and .warnings == 0 and .count == 48' "$TMPDIR/parity.json" >/dev/null
    jq -e '.hotkeys[] | select(.chain == "super + r : Left" and .sync == true and .command == "echo sync-resize l")' "$TMPDIR/parity.json" >/dev/null
    jq -e '.hotkeys[] | select(.chain == "shift + XF86MonBrightnessDown" and .command == "echo -10")' "$TMPDIR/parity.json" >/dev/null

    jq -s '{aevora: .[0], zephyrus: .[1], parityCount: .[2].count}' "$TMPDIR/aevora.json" "$TMPDIR/zephyrus.json" "$TMPDIR/parity.json" > "$out"
  ''
