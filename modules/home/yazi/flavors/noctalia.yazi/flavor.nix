{
  mgr = {
    cwd = {fg = "#e5e1e4";};
    find_keyword = {
      fg = "#ffb4ab";
      bold = true;
      italic = true;
      underline = true;
    };
    find_position = {
      fg = "#ffb4ab";
      bold = true;
      italic = true;
    };
    marker_copied = {
      fg = "#4f3243";
      bg = "#4f3243";
    };
    marker_cut = {
      fg = "#4f3243";
      bg = "#4f3243";
    };
    marker_marked = {
      fg = "#ffb4ab";
      bg = "#ffb4ab";
    };
    marker_selected = {
      fg = "#e4bbd0";
      bg = "#e4bbd0";
    };
    count_copied = {
      fg = "#c19aaf";
      bg = "#4f3243";
    };
    count_cut = {
      fg = "#c19aaf";
      bg = "#4f3243";
    };
    count_selected = {
      fg = "#2f2e47";
      bg = "#e4bbd0";
    };
    border_style = {fg = "#c7c3e3";};
  };
  status = {
    overall = {fg = "#c7c3e3";};
    sep_left = {
      open = "";
      close = "";
    };
    sep_right = {
      open = "";
      close = "";
    };
    progress_label = {bold = true;};
    progress_normal = {
      fg = "#c7c3e3";
      bg = "#141315";
    };
    progress_error = {
      fg = "#ffb4ab";
      bg = "#141315";
    };
    perm_type = {fg = "#c8c4d3";};
    perm_write = {fg = "#e4bbd0";};
    perm_exec = {fg = "#ffb4ab";};
    perm_read = {fg = "#4f3243";};
    perm_sep = {fg = "#3a3852";};
  };
  mode = {
    normal_main = {
      bg = "#c7c3e3";
      fg = "#2f2e47";
      bold = true;
    };
    normal_alt = {
      bg = "#47464d";
      fg = "#c9c5ce";
    };
    select_main = {
      bg = "#c8c4d3";
      fg = "#302f3a";
      bold = true;
    };
    select_alt = {
      bg = "#47464d";
      fg = "#c9c5ce";
    };
    unset_main = {
      bg = "#e4bbd0";
      fg = "#432838";
      bold = true;
    };
    unset_alt = {
      bg = "#47464d";
      fg = "#c9c5ce";
    };
  };
  input = {
    border = {fg = "#c7c3e3";};
    title = {};
    value = {fg = "#e5e1e4";};
    selected = {reversed = true;};
  };
  tabs = {
    active = {
      fg = "#141315";
      bold = true;
      bg = "#c7c3e3";
    };
    inactive = {
      fg = "#c8c4d3";
      bg = "#141315";
    };
    sep_inner = {
      open = "";
      close = "";
    };
  };
  cmp = {
    border = {
      fg = "#c7c3e3";
      bg = "#2f2e47";
    };
  };
  tasks = {
    border = {fg = "#c7c3e3";};
    title = {};
    hovered = {
      fg = "#4f3243";
      underline = true;
    };
  };
  which = {
    cols = 3;
    mask = {bg = "#141315";};
    cand = {fg = "#c7c3e3";};
    rest = {fg = "#2f2e47";};
    desc = {fg = "#e5e1e4";};
    separator = " ▶ ";
    separator_style = {fg = "#e5e1e4";};
  };
  spot = {
    border = {fg = "#c7c3e3";};
    title = {fg = "#c7c3e3";};
    tbl_col = {fg = "#e5e1e4";};
    tbl_cell = {
      fg = "#e5e1e4";
      bg = "#141315";
    };
  };
  help = {
    on = {fg = "#e5e1e4";};
    run = {fg = "#e5e1e4";};
    hovered = {
      reversed = true;
      bold = true;
    };
    footer = {
      fg = "#302f3a";
      bg = "#c8c4d3";
    };
  };
  notify = {
    title_info = {fg = "#e4bbd0";};
    title_warn = {fg = "#c7c3e3";};
    title_error = {fg = "#ffb4ab";};
  };
  filetype = {
    rules = [
      {
        mime = "image/*";
        fg = "#c7c3e3";
      }
      {
        mime = "{audio,video}/*";
        fg = "#e4bbd0";
      }
      {
        mime = "application/{zip,rar,7z*,tar,gzip,xz,zstd,bzip*,lzma,compress,archive,cpio,arj,xar,ms-cab*}";
        fg = "#c8c4d3";
      }
      {
        mime = "application/{pdf,doc,rtf}";
        fg = "#e4bbd0";
      }
      {
        mime = "*";
        is = "orphan";
        fg = "#ffdad6";
        bg = "#93000a";
      }
      {
        mime = "application/*exec*";
        fg = "#ffb4ab";
      }
      {
        url = "*";
        fg = "#e5e1e4";
      }
      {
        url = "*/";
        fg = "#c7c3e3";
      }
    ];
  };
  icon = {
    globs = [];
    dirs = [
      {
        name = ".config";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".git";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".github";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".npm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Desktop";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Development";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Documents";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Downloads";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Library";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Movies";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Music";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Pictures";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Public";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Videos";
        text = "";
        fg = "#c7c3e3";
      }
    ];
    files = [
      {
        name = ".babelrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".bash_profile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".bashrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".clang-format";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".clang-tidy";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".codespellrc";
        text = "󰓆";
        fg = "#c7c3e3";
      }
      {
        name = ".condarc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".dockerignore";
        text = "󰡨";
        fg = "#c7c3e3";
      }
      {
        name = ".ds_store";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".editorconfig";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".env";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".eslintignore";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".eslintrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".git-blame-ignore-revs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".gitattributes";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".gitconfig";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".gitignore";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".gitlab-ci.yml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".gitmodules";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".gtkrc-2.0";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".gvimrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".justfile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".luacheckrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".luaurc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".mailmap";
        text = "󰊢";
        fg = "#c7c3e3";
      }
      {
        name = ".nanorc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".npmignore";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".npmrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".nuxtrc";
        text = "󱄆";
        fg = "#c7c3e3";
      }
      {
        name = ".nvmrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".pnpmfile.cjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".pre-commit-config.yaml";
        text = "󰛢";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierignore";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierrc.cjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierrc.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierrc.json";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierrc.json5";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierrc.mjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierrc.toml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierrc.yaml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".prettierrc.yml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".pylintrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".settings.json";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".SRCINFO";
        text = "󰣇";
        fg = "#c7c3e3";
      }
      {
        name = ".vimrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".Xauthority";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".xinitrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".Xresources";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".xsession";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".zprofile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".zshenv";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = ".zshrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "_gvimrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "_vimrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "AUTHORS";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "AUTHORS.txt";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "brewfile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bspwmrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "build";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "build.gradle";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "build.zig.zon";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bun.lock";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bun.lockb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cantorrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "checkhealth";
        text = "󰓙";
        fg = "#c7c3e3";
      }
      {
        name = "cmakelists.txt";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "code_of_conduct";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "code_of_conduct.md";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "commit_editmsg";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "commitlint.config.js";
        text = "󰜘";
        fg = "#c7c3e3";
      }
      {
        name = "commitlint.config.ts";
        text = "󰜘";
        fg = "#c7c3e3";
      }
      {
        name = "compose.yaml";
        text = "󰡨";
        fg = "#c7c3e3";
      }
      {
        name = "compose.yml";
        text = "󰡨";
        fg = "#c7c3e3";
      }
      {
        name = "config";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "containerfile";
        text = "󰡨";
        fg = "#c7c3e3";
      }
      {
        name = "copying";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "copying.lesser";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Directory.Build.props";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Directory.Build.targets";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Directory.Packages.props";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "docker-compose.yaml";
        text = "󰡨";
        fg = "#c7c3e3";
      }
      {
        name = "docker-compose.yml";
        text = "󰡨";
        fg = "#c7c3e3";
      }
      {
        name = "dockerfile";
        text = "󰡨";
        fg = "#c7c3e3";
      }
      {
        name = "eslint.config.cjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "eslint.config.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "eslint.config.mjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "eslint.config.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ext_typoscript_setup.txt";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "favicon.ico";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fp-info-cache";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fp-lib-table";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "FreeCAD.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Gemfile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gnumakefile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "go.mod";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "go.sum";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "go.work";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gradle-wrapper.properties";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gradle.properties";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gradlew";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "groovy";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gruntfile.babel.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gruntfile.coffee";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gruntfile.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gruntfile.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gtkrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gulpfile.babel.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gulpfile.coffee";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gulpfile.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gulpfile.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hypridle.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hyprland.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hyprlandd.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hyprlock.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hyprpaper.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hyprsunset.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "i18n.config.js";
        text = "󰗊";
        fg = "#c7c3e3";
      }
      {
        name = "i18n.config.ts";
        text = "󰗊";
        fg = "#c7c3e3";
      }
      {
        name = "i3blocks.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "i3status.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "index.theme";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ionic.config.json";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "Jenkinsfile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "justfile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kalgebrarc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kdeglobals";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kdenlive-layoutsrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kdenliverc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kritadisplayrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kritarc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "license";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "license.md";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "lxde-rc.xml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "lxqt.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "makefile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mix.lock";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mpv.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "next.config.cjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "next.config.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "next.config.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "node_modules";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "nuxt.config.cjs";
        text = "󱄆";
        fg = "#c7c3e3";
      }
      {
        name = "nuxt.config.js";
        text = "󱄆";
        fg = "#c7c3e3";
      }
      {
        name = "nuxt.config.mjs";
        text = "󱄆";
        fg = "#c7c3e3";
      }
      {
        name = "nuxt.config.ts";
        text = "󱄆";
        fg = "#c7c3e3";
      }
      {
        name = "package-lock.json";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "package.json";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "PKGBUILD";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "platformio.ini";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "playwright.config.cjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "playwright.config.cts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "playwright.config.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "playwright.config.mjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "playwright.config.mts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "playwright.config.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pnpm-lock.yaml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pnpm-workspace.yaml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pom.xml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "prettier.config.cjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "prettier.config.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "prettier.config.mjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "prettier.config.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "prisma.config.mts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "prisma.config.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "procfile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "PrusaSlicer.ini";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "PrusaSlicerGcodeViewer.ini";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "py.typed";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "QtProject.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "rakefile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "readme";
        text = "󰂺";
        fg = "#c7c3e3";
      }
      {
        name = "readme.md";
        text = "󰂺";
        fg = "#c7c3e3";
      }
      {
        name = "rmd";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "robots.txt";
        text = "󰚩";
        fg = "#c7c3e3";
      }
      {
        name = "security";
        text = "󰒃";
        fg = "#c7c3e3";
      }
      {
        name = "security.md";
        text = "󰒃";
        fg = "#c7c3e3";
      }
      {
        name = "settings.gradle";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "svelte.config.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sxhkdrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sym-lib-table";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tailwind.config.js";
        text = "󱏿";
        fg = "#c7c3e3";
      }
      {
        name = "tailwind.config.mjs";
        text = "󱏿";
        fg = "#c7c3e3";
      }
      {
        name = "tailwind.config.ts";
        text = "󱏿";
        fg = "#c7c3e3";
      }
      {
        name = "tmux.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tmux.conf.local";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tsconfig.json";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "unlicense";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vagrantfile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vercel.json";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vite.config.cjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vite.config.cts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vite.config.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vite.config.mjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vite.config.mts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vite.config.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vitest.config.cjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vitest.config.cts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vitest.config.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vitest.config.mjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vitest.config.mts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vitest.config.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vlcrc";
        text = "󰕼";
        fg = "#c7c3e3";
      }
      {
        name = "webpack";
        text = "󰜫";
        fg = "#c7c3e3";
      }
      {
        name = "weston.ini";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "workspace";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "wrangler.jsonc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "wrangler.toml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xdph.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xmobarrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xmobarrc.hs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xmonad.hs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xorg.conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xsettingsd.conf";
        text = "";
        fg = "#c7c3e3";
      }
    ];
    exts = [
      {
        name = "3gp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "3mf";
        text = "󰆧";
        fg = "#c7c3e3";
      }
      {
        name = "7z";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "a";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "aac";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ada";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "adb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ads";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ai";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "aif";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "aiff";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "android";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ape";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "apk";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "apl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "app";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "applescript";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "asc";
        text = "󰦝";
        fg = "#c7c3e3";
      }
      {
        name = "asm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ass";
        text = "󰨖";
        fg = "#c7c3e3";
      }
      {
        name = "astro";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "avif";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "awk";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "azcli";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bak";
        text = "󰁯";
        fg = "#c7c3e3";
      }
      {
        name = "bash";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bat";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bazel";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bib";
        text = "󱉟";
        fg = "#c7c3e3";
      }
      {
        name = "bicep";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bicepparam";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bin";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "blade.php";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "blend";
        text = "󰂫";
        fg = "#c7c3e3";
      }
      {
        name = "blp";
        text = "󰺾";
        fg = "#c7c3e3";
      }
      {
        name = "bmp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bqn";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "brep";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "bz";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bz2";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bz3";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "bzl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "c";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "c++";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cache";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cast";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cbl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ccm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cfc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cfg";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cfm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "clj";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cljc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cljd";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cljs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cmake";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cob";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cobol";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "coffee";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "conda";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "conf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "config.ru";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cow";
        text = "󰆚";
        fg = "#c7c3e3";
      }
      {
        name = "cp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cpp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cppm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cpy";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cr";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "crdownload";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cs";
        text = "󰌛";
        fg = "#c7c3e3";
      }
      {
        name = "csh";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cshtml";
        text = "󱦗";
        fg = "#c7c3e3";
      }
      {
        name = "cson";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "csproj";
        text = "󰪮";
        fg = "#c7c3e3";
      }
      {
        name = "css";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "csv";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cu";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cue";
        text = "󰲹";
        fg = "#c7c3e3";
      }
      {
        name = "cuh";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cxx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "cxxm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "d";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "d.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "dart";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "db";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "dconf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "desktop";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "diff";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "dll";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "doc";
        text = "󰈬";
        fg = "#c7c3e3";
      }
      {
        name = "Dockerfile";
        text = "󰡨";
        fg = "#c7c3e3";
      }
      {
        name = "dockerignore";
        text = "󰡨";
        fg = "#c7c3e3";
      }
      {
        name = "docx";
        text = "󰈬";
        fg = "#c7c3e3";
      }
      {
        name = "dot";
        text = "󱁉";
        fg = "#c7c3e3";
      }
      {
        name = "download";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "drl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "dropbox";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "dump";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "dwg";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "dxf";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "ebook";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ebuild";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "edn";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "eex";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ejs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "el";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "elc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "elf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "elm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "eln";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "env";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "eot";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "epp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "epub";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "erb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "erl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ex";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "exe";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "exs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "f#";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "f3d";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "f90";
        text = "󱈚";
        fg = "#c7c3e3";
      }
      {
        name = "fbx";
        text = "󰆧";
        fg = "#c7c3e3";
      }
      {
        name = "fcbak";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fcmacro";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fcmat";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fcparam";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fcscript";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fcstd";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fcstd1";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fctb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fctl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fdmdownload";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "feature";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fish";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "flac";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "flc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "flf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fnl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fodg";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fodp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fods";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fodt";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "frag";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fsi";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fsscript";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "fsx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gcode";
        text = "󰐫";
        fg = "#c7c3e3";
      }
      {
        name = "gd";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gemspec";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "geom";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gif";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "git";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "glb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gleam";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "glsl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gnumakefile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "go";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "godot";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gpr";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gql";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gradle";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "graphql";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gresource";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "gv";
        text = "󱁉";
        fg = "#c7c3e3";
      }
      {
        name = "gz";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "h";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "haml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hbs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "heex";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hex";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hh";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hpp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hrl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "htm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "html";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "http";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "huff";
        text = "󰡘";
        fg = "#c7c3e3";
      }
      {
        name = "hurl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "hxx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ical";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "icalendar";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ico";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ics";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ifb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ifc";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "ige";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "iges";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "igs";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "image";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "img";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "import";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "info";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ini";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ino";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ipynb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "iso";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ixx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "jar";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "java";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "jl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "jpeg";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "jpg";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "json";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "json5";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "jsonc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "jsx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "jwmrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "jxl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kbx";
        text = "󰯄";
        fg = "#c7c3e3";
      }
      {
        name = "kdb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kdbx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kdenlive";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kdenlivetitle";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kicad_dru";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kicad_mod";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kicad_pcb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kicad_prl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kicad_pro";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kicad_sch";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kicad_sym";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kicad_wks";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ko";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kpp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kra";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "krz";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ksh";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kt";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "kts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "lck";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "leex";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "less";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "lff";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "lhs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "lib";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "license";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "liquid";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "lock";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "log";
        text = "󰌱";
        fg = "#c7c3e3";
      }
      {
        name = "lrc";
        text = "󰨖";
        fg = "#c7c3e3";
      }
      {
        name = "lua";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "luac";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "luau";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "m";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "m3u";
        text = "󰲹";
        fg = "#c7c3e3";
      }
      {
        name = "m3u8";
        text = "󰲹";
        fg = "#c7c3e3";
      }
      {
        name = "m4a";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "m4v";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "magnet";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "makefile";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "markdown";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "material";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "md";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "md5";
        text = "󰕥";
        fg = "#c7c3e3";
      }
      {
        name = "mdx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mint";
        text = "󰌪";
        fg = "#c7c3e3";
      }
      {
        name = "mjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mk";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mkv";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mli";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mo";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mobi";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mojo";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mov";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mp3";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mp4";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mpp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "msf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "mustache";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "nfo";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "nim";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "nix";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "norg";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "nswag";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "nu";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "o";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "obj";
        text = "󰆧";
        fg = "#c7c3e3";
      }
      {
        name = "odf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "odg";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "odin";
        text = "󰟢";
        fg = "#c7c3e3";
      }
      {
        name = "odp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ods";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "odt";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "oga";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ogg";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ogv";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ogx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "opus";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "org";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "otf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "out";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "part";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "patch";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pck";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pcm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pdf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "php";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pls";
        text = "󰲹";
        fg = "#c7c3e3";
      }
      {
        name = "ply";
        text = "󰆧";
        fg = "#c7c3e3";
      }
      {
        name = "pm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "png";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "po";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pot";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ppt";
        text = "󰈧";
        fg = "#c7c3e3";
      }
      {
        name = "pptx";
        text = "󰈧";
        fg = "#c7c3e3";
      }
      {
        name = "prisma";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pro";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ps1";
        text = "󰨊";
        fg = "#c7c3e3";
      }
      {
        name = "psb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "psd";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "psd1";
        text = "󰨊";
        fg = "#c7c3e3";
      }
      {
        name = "psm1";
        text = "󰨊";
        fg = "#c7c3e3";
      }
      {
        name = "pub";
        text = "󰷖";
        fg = "#c7c3e3";
      }
      {
        name = "pxd";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pxi";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "py";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pyc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pyd";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pyi";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pyo";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pyw";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "pyx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "qm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "qml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "qrc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "qss";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "query";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "R";
        text = "󰟔";
        fg = "#c7c3e3";
      }
      {
        name = "r";
        text = "󰟔";
        fg = "#c7c3e3";
      }
      {
        name = "rake";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "rar";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "rasi";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "razor";
        text = "󱦘";
        fg = "#c7c3e3";
      }
      {
        name = "rb";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "res";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "resi";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "rlib";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "rmd";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "rproj";
        text = "󰗆";
        fg = "#c7c3e3";
      }
      {
        name = "rs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "rss";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "s";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sass";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sbt";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "scad";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "scala";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "scm";
        text = "󰘧";
        fg = "#c7c3e3";
      }
      {
        name = "scss";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sh";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sha1";
        text = "󰕥";
        fg = "#c7c3e3";
      }
      {
        name = "sha224";
        text = "󰕥";
        fg = "#c7c3e3";
      }
      {
        name = "sha256";
        text = "󰕥";
        fg = "#c7c3e3";
      }
      {
        name = "sha384";
        text = "󰕥";
        fg = "#c7c3e3";
      }
      {
        name = "sha512";
        text = "󰕥";
        fg = "#c7c3e3";
      }
      {
        name = "sig";
        text = "󰘧";
        fg = "#c7c3e3";
      }
      {
        name = "signature";
        text = "󰘧";
        fg = "#c7c3e3";
      }
      {
        name = "skp";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "sldasm";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "sldprt";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "slim";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sln";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "slnx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "slvs";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "sml";
        text = "󰘧";
        fg = "#c7c3e3";
      }
      {
        name = "so";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sol";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "spec.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "spec.jsx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "spec.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "spec.tsx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "spx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sql";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sqlite";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sqlite3";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "srt";
        text = "󰨖";
        fg = "#c7c3e3";
      }
      {
        name = "ssa";
        text = "󰨖";
        fg = "#c7c3e3";
      }
      {
        name = "ste";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "step";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "stl";
        text = "󰆧";
        fg = "#c7c3e3";
      }
      {
        name = "stories.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "stories.jsx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "stories.mjs";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "stories.svelte";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "stories.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "stories.tsx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "stories.vue";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "stp";
        text = "󰻫";
        fg = "#c7c3e3";
      }
      {
        name = "strings";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "styl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sub";
        text = "󰨖";
        fg = "#c7c3e3";
      }
      {
        name = "sublime";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "suo";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "sv";
        text = "󰍛";
        fg = "#c7c3e3";
      }
      {
        name = "svelte";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "svg";
        text = "󰜡";
        fg = "#c7c3e3";
      }
      {
        name = "svgz";
        text = "󰜡";
        fg = "#c7c3e3";
      }
      {
        name = "svh";
        text = "󰍛";
        fg = "#c7c3e3";
      }
      {
        name = "swift";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "t";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tbc";
        text = "󰛓";
        fg = "#c7c3e3";
      }
      {
        name = "tcl";
        text = "󰛓";
        fg = "#c7c3e3";
      }
      {
        name = "templ";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "terminal";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "test.js";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "test.jsx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "test.ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "test.tsx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tex";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tfvars";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tgz";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tmpl";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tmux";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "toml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "torrent";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tres";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ts";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tscn";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tsconfig";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "tsx";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ttf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "twig";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "txt";
        text = "󰈙";
        fg = "#c7c3e3";
      }
      {
        name = "txz";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "typ";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "typoscript";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "ui";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "v";
        text = "󰍛";
        fg = "#c7c3e3";
      }
      {
        name = "vala";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vert";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vh";
        text = "󰍛";
        fg = "#c7c3e3";
      }
      {
        name = "vhd";
        text = "󰍛";
        fg = "#c7c3e3";
      }
      {
        name = "vhdl";
        text = "󰍛";
        fg = "#c7c3e3";
      }
      {
        name = "vi";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vim";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vsh";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vsix";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "vue";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "wasm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "wav";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "webm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "webmanifest";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "webp";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "webpack";
        text = "󰜫";
        fg = "#c7c3e3";
      }
      {
        name = "wma";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "wmv";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "woff";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "woff2";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "wrl";
        text = "󰆧";
        fg = "#c7c3e3";
      }
      {
        name = "wrz";
        text = "󰆧";
        fg = "#c7c3e3";
      }
      {
        name = "wv";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "wvc";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "x";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xaml";
        text = "󰙳";
        fg = "#c7c3e3";
      }
      {
        name = "xcf";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xcplayground";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xcstrings";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xls";
        text = "󰈛";
        fg = "#c7c3e3";
      }
      {
        name = "xlsx";
        text = "󰈛";
        fg = "#c7c3e3";
      }
      {
        name = "xm";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xml";
        text = "󰗀";
        fg = "#c7c3e3";
      }
      {
        name = "xpi";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xslt";
        text = "󰗀";
        fg = "#c7c3e3";
      }
      {
        name = "xul";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "xz";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "yaml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "yml";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "zig";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "zip";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "zsh";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "zst";
        text = "";
        fg = "#c7c3e3";
      }
      {
        name = "🔥";
        text = "";
        fg = "#c7c3e3";
      }
    ];
    conds = [
      {
        "if" = "orphan";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "link";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "block";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "char";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "fifo";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "sock";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "sticky";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "dummy";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "dir";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "exec";
        text = "";
        fg = "#c7c3e3";
      }
      {
        "if" = "!dir";
        text = "";
        fg = "#c7c3e3";
      }
    ];
  };
}
