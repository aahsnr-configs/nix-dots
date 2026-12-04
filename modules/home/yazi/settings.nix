# Yazi settings (yazi.toml): layout ratios, preview limits, worker pool, file openers, and git fetcher.
# Updated for Yazi 26.9.1 schema (typed worker counts and %s / %s1 opener placeholders).
{
  mgr = {
    ratio = [
      1
      4
      3
    ];
    sort_by = "alphabetical";
    sort_sensitive = false;
    sort_reverse = false;
    sort_dir_first = true;
    sort_translit = false;
    show_hidden = true;
    show_symlink = true;
    linemode = "size";
    scrolloff = 5;
    title_format = "Yazi: {cwd}";
  };
  preview = {
    wrap = "no";
    tab_size = 2;
    max_width = 900;
    max_height = 1800;
    image_filter = "lanczos3";
    image_quality = 80;
    cache_dir = "";
  };
  tasks = {
    file_workers = 4;
    plugin_workers = 5;
    fetch_workers = 4;
    preload_workers = 4;
    process_workers = 4;
    bizarre_retry = 5;
    suppress_preload = false;
  };
  input = {
    cursor_blink = true;
  };
  confirm = {
    trash_title = "Move {n} selected file(s) to trash?";
    delete_title = "Permanently delete {n} selected file(s)?";
    overwrite_title = "Overwrite file?";
  };
  pick = {
    open_title = "Open with:";
  };
  opener = {
    edit = [
      {
        run = "nvim %s";
        desc = "Neovim";
        block = true;
        for = "unix";
      }
    ];
    view_pdf = [
      {
        run = "zathura %s";
        desc = "Zathura";
        orphan = true;
        for = "linux";
      }
      {
        run = "xdg-open %s1";
        desc = "Default PDF viewer";
        for = "linux";
      }
    ];
    view_image = [
      {
        run = "imv %s";
        desc = "imv";
        orphan = true;
        for = "linux";
      }
      {
        run = "xdg-open %s1";
        desc = "Default viewer";
        for = "linux";
      }
    ];
    view_video = [
      {
        run = "mpv %s";
        desc = "mpv";
        orphan = true;
        for = "linux";
      }
      {
        run = "xdg-open %s1";
        desc = "Default player";
        for = "linux";
      }
    ];
    view_audio = [
      {
        run = "mpv --no-video %s";
        desc = "mpv (audio)";
        orphan = true;
        for = "linux";
      }
      {
        run = "xdg-open %s1";
        desc = "Default player";
        for = "linux";
      }
    ];
    view_office = [
      {
        run = "onlyoffice-desktopeditors %s";
        desc = "ONLYOFFICE";
        orphan = true;
        for = "linux";
      }
      {
        run = "xdg-open %s1";
        desc = "Default viewer";
        for = "linux";
      }
    ];
    open = [
      {
        run = "xdg-open %s1";
        desc = "Open with system default";
        for = "linux";
      }
    ];
  };
  open = {
    prepend_rules = [
      {
        url = "*.{html,htm,xhtml}";
        use = [
          "open"
          "edit"
        ];
      }
      {
        mime = "application/pdf";
        use = [
          "view_pdf"
        ];
      }
      {
        mime = "image/*";
        use = [
          "view_image"
        ];
      }
      {
        mime = "video/*";
        use = [
          "view_video"
        ];
      }
      {
        mime = "audio/*";
        use = [
          "view_audio"
        ];
      }
      {
        mime = "application/vnd.openxmlformats-officedocument.*";
        use = [
          "view_office"
        ];
      }
      {
        mime = "application/vnd.ms-*";
        use = [
          "view_office"
        ];
      }
      {
        mime = "application/vnd.oasis.opendocument.*";
        use = [
          "view_office"
        ];
      }
      {
        mime = "application/msword";
        use = [
          "view_office"
        ];
      }
      {
        url = "*.{doc,docx,odt,xls,xlsx,ods,ppt,pptx,odp}";
        use = [
          "view_office"
        ];
      }
      {
        url = "*.{py,pyw,ipynb}";
        use = [
          "edit"
        ];
      }
      {
        url = "*.{js,mjs,cjs,ts,tsx,jsx,vue,svelte}";
        use = [
          "edit"
        ];
      }
      {
        url = "*.{rs,go,c,cc,cpp,h,hpp,cs,java,kt,swift}";
        use = [
          "edit"
        ];
      }
      {
        url = "*.{rb,php,lua,ex,exs,erl,hs,elm,ml,clj}";
        use = [
          "edit"
        ];
      }
      {
        url = "*.{sh,bash,zsh,fish,nu,ps1,bat}";
        use = [
          "edit"
        ];
      }
      {
        url = "*.{css,scss,sass,less}";
        use = [
          "edit"
        ];
      }
      {
        url = "*.{json,jsonc,toml,yaml,yml,xml,ini,cfg,conf}";
        use = [
          "edit"
        ];
      }
      {
        url = "*.{md,mdx,rst,org,txt,log,csv,tsv}";
        use = [
          "edit"
        ];
      }
      {
        url = "*.{tf,hcl,nix,dockerfile,dockerignore}";
        use = [
          "edit"
        ];
      }
      {
        url = ".{env,gitignore,gitconfig,gitattributes,editorconfig}";
        use = [
          "edit"
        ];
      }
      {
        mime = "text/*";
        use = [
          "edit"
        ];
      }
      {
        mime = "application/json";
        use = [
          "edit"
        ];
      }
      {
        mime = "application/xml";
        use = [
          "edit"
        ];
      }
      {
        mime = "application/javascript";
        use = [
          "edit"
        ];
      }
      {
        mime = "application/x-sh";
        use = [
          "edit"
        ];
      }
      {
        mime = "application/{zip,rar,7z*,tar,gzip,xz,zstd,bzip*,lzma,compress,archive,cpio,arj,xar,ms-cab*}";
        use = [
          "open"
        ];
      }
    ];
  };
  plugin = {
    prepend_fetchers = [
      {
        url = "*";
        run = "git";
        group = "git";
      }
      {
        url = "*/";
        run = "git";
        group = "git";
      }
    ];
  };
}
