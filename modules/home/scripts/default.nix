{pkgs, ...}: let
  inherit (pkgs) lib;

  # Package the multi-account Git + SSH setup Bash script with pinned runtime tools.
  # `writeShellApplication` automatically runs `bash -n` and `shellcheck` in checkPhase.
  gitSetup = pkgs.writeShellApplication {
    name = "git-setup";
    runtimeInputs = [
      pkgs.git
      pkgs.openssh
      pkgs.gawk
      pkgs.diffutils
      pkgs.coreutils
      pkgs.gnugrep
      pkgs.gh
    ];
    text = builtins.readFile ./bash/git-setup;
  };

  # Package the post-first-boot NixOS setup & Phase-2 agenix switchover script.
  # `writeShellApplication` automatically runs `bash -n` and `shellcheck` in checkPhase.
  postInstallSetup = pkgs.writeShellApplication {
    name = "post-install-setup";
    runtimeInputs = [
      pkgs.age
      pkgs.openssh
      pkgs.git
      pkgs.gh
      pkgs.mkpasswd
      pkgs.gawk
      pkgs.gnused
      pkgs.gnugrep
      pkgs.coreutils
      pkgs.diffutils
      pkgs.findutils
    ];
    text = builtins.readFile ./bash/post-install-setup;
  };

  # Package the automated GitHub CLI SSH authentication + signing key uploader.
  # `writeShellApplication` automatically runs `bash -n` and `shellcheck` in checkPhase.
  ghUploadSshKeys = pkgs.writeShellApplication {
    name = "gh-upload-ssh-keys";
    runtimeInputs = [
      pkgs.gh
      pkgs.openssh
      pkgs.jq
      pkgs.gawk
      pkgs.gnugrep
      pkgs.coreutils
    ];
    text = builtins.readFile ./bash/gh-upload-ssh-keys;
  };

  # Package the instant Stylix specialisation switcher with pinned non-setuid tools.
  # Note: intentionally omits pkgs.sudo (uses /run/wrappers/bin/sudo) and pkgs.hyprland
  # (uses the running flake compositor's hyprctl on PATH).
  themeSwitch = pkgs.writeShellApplication {
    name = "theme-switch";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.fzf
      pkgs.gnugrep
      pkgs.gnused
      pkgs.libnotify
      pkgs.procps
      pkgs.systemd
    ];
    text = builtins.readFile ./bash/theme-switch;
  };

  # Package a standalone Python 3 stdlib CLI script with syntax checking and
  # optional runtime CLI dependencies appended to PATH (preserving `$0` and
  # user overrides like `$EDITOR`).
  mkPythonScript = {
    name,
    src,
    runtimeInputs ? [],
  }:
    pkgs.runCommandLocal name {
      nativeBuildInputs = [
        pkgs.python3
        pkgs.makeWrapper
      ];
      meta.mainProgram = name;
    } ''
      mkdir -p "$out/bin"
      {
        printf '#!%s\n' "${pkgs.python3}/bin/python3"
        cat ${src}
      } > "$out/bin/${name}"
      chmod +x "$out/bin/${name}"
      PYTHONPYCACHEPREFIX="$TMPDIR/pycache" python3 -m py_compile "$out/bin/${name}"
      ${lib.optionalString (runtimeInputs != []) ''
        wrapProgram "$out/bin/${name}" \
          --inherit-argv0 \
          --suffix PATH : "${lib.makeBinPath runtimeInputs}"
      ''}
    '';

  pythonScripts = [
    (mkPythonScript {
      name = "fconf";
      src = ./python/fconf.py;
      runtimeInputs = [pkgs.fd pkgs.fzf pkgs.bat];
    })
    (mkPythonScript {
      name = "fe";
      src = ./python/fe.py;
      runtimeInputs = [pkgs.fd pkgs.fzf pkgs.bat];
    })
    (mkPythonScript {
      name = "fetch-image";
      src = ./python/fetch-image.py;
    })
    (mkPythonScript {
      name = "ff";
      src = ./python/ff.py;
      runtimeInputs = [pkgs.fd pkgs.findutils];
    })
    (mkPythonScript {
      name = "fkill";
      src = ./python/fkill.py;
      runtimeInputs = [pkgs.fzf pkgs.procps];
    })
    (mkPythonScript {
      name = "fp";
      src = ./python/fp.py;
      runtimeInputs = [pkgs.fd pkgs.fzf pkgs.bat pkgs.coreutils pkgs.tree];
    })
    (mkPythonScript {
      name = "fssh";
      src = ./python/fssh.py;
      runtimeInputs = [pkgs.fzf pkgs.openssh pkgs.gnugrep pkgs.util-linux];
    })
    (mkPythonScript {
      name = "rmi";
      src = ./python/rmi.py;
    })
    (mkPythonScript {
      name = "rmtmp";
      src = ./python/rmtmp.py;
    })
    (mkPythonScript {
      name = "screenshot";
      src = ./python/screenshot.py;
      runtimeInputs = [pkgs.grim pkgs.slurp pkgs.swappy];
    })
    (mkPythonScript {
      name = "se";
      src = ./python/se.py;
      runtimeInputs = [pkgs.ripgrep pkgs.fzf pkgs.bat];
    })
  ];
in {
  home.packages = [gitSetup postInstallSetup ghUploadSshKeys themeSwitch] ++ pythonScripts;
}
