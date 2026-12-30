# LazyVim v16.1.0 coding & syntax layer: blink.cmp, friendly-snippets,
# mini.ai / mini.pairs / mini.surround, ts-comments, ts-autotag, and Treesitter.
{
  config,
  lib,
  ...
}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    friendly-snippets.enable = true;

    # LazyVim blink.cmp completion engine with LazyDev + native Nixpkgs Rust fuzzy matcher.
    blink-cmp = {
      enable = true;
      settings = {
        keymap.preset = "enter";
        appearance.nerd_font_variant = "mono";
        completion = {
          accept.auto_brackets.enabled = true;
          menu.draw.treesitter = ["lsp"];
          documentation = {
            auto_show = true;
            auto_show_delay_ms = 200;
          };
          ghost_text.enabled = true;
        };
        sources = {
          default = [
            "lazydev"
            "lsp"
            "path"
            "snippets"
            "buffer"
          ];
          providers.lazydev = {
            name = "LazyDev";
            module = "lazydev.integrations.blink";
            score_offset = 100;
          };
        };
        cmdline.enabled = false;
        fuzzy.implementation = "prefer_rust_with_warning";
        signature.enabled = true;
      };
    };

    # LazyVim mini.ai, mini.pairs, and mini.surround (merged with `ui.nix`'s mini.icons & hipatterns).
    mini.modules = {
      ai = {
        n_lines = 500;
        custom_textobjects = {
          o = mkRaw ''
            require("mini.ai").gen_spec.treesitter({
              a = { "@block.outer", "@conditional.outer", "@loop.outer" },
              i = { "@block.inner", "@conditional.inner", "@loop.inner" },
            })
          '';
          f = mkRaw ''
            require("mini.ai").gen_spec.treesitter({ a = "@function.outer", i = "@function.inner" })
          '';
          c = mkRaw ''
            require("mini.ai").gen_spec.treesitter({ a = "@class.outer", i = "@class.inner" })
          '';
          t = [
            "<([%p%w]-)%f[^<%w][^<>]->.-</%1>"
            "^<.->().*()</[^/]->$"
          ];
          d = ["%f[%d]%d+"];
          e = [
            [
              "%u[%l%d]+%f[^%l%d]"
              "%f[%S][%l%d]+%f[^%l%d]"
              "%f[%P][%l%d]+%f[^%l%d]"
              "^[%l%d]+%f[^%l%d]"
            ]
            "^().*()$"
          ];
          u = mkRaw ''require("mini.ai").gen_spec.function_call()'';
          U = mkRaw ''require("mini.ai").gen_spec.function_call({ name_pattern = "[%w_]" })'';
        };
      };

      pairs = {
        modes = {
          insert = true;
          command = true;
          terminal = false;
        };
        skip_next = "[=[[%w%%%'%[%\"%.%`%$]]=]";
        skip_ts = ["string"];
        skip_unbalanced = true;
        markdown = true;
      };

      surround = {
        mappings = {
          add = "gsa";
          delete = "gsd";
          find = "gsf";
          find_left = "gsF";
          highlight = "gsh";
          replace = "gsr";
          update_n_lines = "gsn";
        };
      };
    };

    ts-comments.enable = true;
    ts-autotag.enable = true;

    # Nix-managed Treesitter grammars covering LazyVim core + selected extras.
    treesitter = {
      enable = true;
      highlight.enable = true;
      indent.enable = true;
      folding.enable = true;
      nixvimInjections = true;
      grammarPackages = with config.plugins.treesitter.package.builtGrammars; [
        bash
        c
        cmake
        cpp
        css
        diff
        dockerfile
        git_config
        git_rebase
        gitattributes
        gitcommit
        gitignore
        html
        javascript
        jsdoc
        json
        json5
        latex
        lua
        luadoc
        luap
        make
        markdown
        markdown_inline
        nix
        printf
        python
        query
        regex
        toml
        tsx
        typescript
        typst
        vim
        vimdoc
        xml
        yaml
      ];
    };

    treesitter-textobjects = {
      enable = true;
      settings.move.set_jumps = true;
    };
  };

  # LazyVim Treesitter-textobjects move keymaps (nvim-treesitter-textobjects `main` API).
  keymaps = [
    {
      mode = ["n" "x" "o"];
      key = "]f";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_next_start("@function.outer", "textobjects") end'';
      options.desc = "Next Function Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "]c";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_next_start("@class.outer", "textobjects") end'';
      options.desc = "Next Class Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "]a";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_next_start("@parameter.inner", "textobjects") end'';
      options.desc = "Next Parameter Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "]F";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_next_end("@function.outer", "textobjects") end'';
      options.desc = "Next Function End";
    }
    {
      mode = ["n" "x" "o"];
      key = "]C";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_next_end("@class.outer", "textobjects") end'';
      options.desc = "Next Class End";
    }
    {
      mode = ["n" "x" "o"];
      key = "]A";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_next_end("@parameter.inner", "textobjects") end'';
      options.desc = "Next Parameter End";
    }
    {
      mode = ["n" "x" "o"];
      key = "[f";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_previous_start("@function.outer", "textobjects") end'';
      options.desc = "Prev Function Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "[c";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_previous_start("@class.outer", "textobjects") end'';
      options.desc = "Prev Class Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "[a";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_previous_start("@parameter.inner", "textobjects") end'';
      options.desc = "Prev Parameter Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "[F";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_previous_end("@function.outer", "textobjects") end'';
      options.desc = "Prev Function End";
    }
    {
      mode = ["n" "x" "o"];
      key = "[C";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_previous_end("@class.outer", "textobjects") end'';
      options.desc = "Prev Class End";
    }
    {
      mode = ["n" "x" "o"];
      key = "[A";
      action = mkRaw ''function() require("nvim-treesitter-textobjects.move").goto_previous_end("@parameter.inner", "textobjects") end'';
      options.desc = "Prev Parameter End";
    }
  ];
}
