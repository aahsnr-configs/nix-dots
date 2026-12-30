# Language extras layered on top of NvChad v2.5: Python (venv-selector, neogen, iron REPL,
# PEP 8 defaults), Bash/Shell (iron REPL, syntax/ShellCheck runner, auto-chmod +x, bats filetype),
# Nix (`nix repl`, parse & flake check runners), C/C++ (clangd-extensions), and Typst (typst-preview).
# LaTeX lives in `latex.nix`; Markdown & prose writing live in `writing.nix`.
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    venv-selector = {
      enable = true;
      settings.options.notify_user_on_venv_activation = true;
    };

    neogen = {
      enable = true;
      settings = {
        snippet_engine = "luasnip";
        languages = {
          python.template.annotation_convention = "google_docstrings";
          sh.template.annotation_convention = "google_bash";
        };
      };
    };

    iron = {
      enable = true;
      settings = {
        config = {
          scratch_repl = true;
          repl_open_cmd = mkRaw "require('iron.view').split.vertical.botright(0.42)";
          repl_definition = {
            python = {
              command = mkRaw ''
                function()
                  local ok, vs = pcall(require, "venv-selector")
                  local py = ok and vs.python and vs.python() or nil
                  if py and py ~= "" then
                    return { py }
                  end
                  return vim.fn.executable("ipython") == 1 and { "ipython", "--no-autoindent" } or { "python3" }
                end
              '';
              format = mkRaw "require('iron.fts.common').bracketed_paste_python";
            };
            sh.command = ["bash"];
            bash.command = ["bash"];
            nix.command = ["nix" "repl"];
          };
        };
        keymaps = {
          toggle_repl = "<leader>rr";
          restart_repl = "<leader>rR";
          send_motion = "<leader>rs";
          visual_send = "<leader>rs";
          send_file = "<leader>rf";
          send_line = "<leader>rl";
          send_paragraph = "<leader>rp";
          send_until_cursor = "<leader>ru";
          interrupt = "<leader>rI";
          clear = "<leader>rC";
          exit = "<leader>rq";
        };
      };
    };

    clangd-extensions = {
      enable = true;
      enableOffsetEncodingWorkaround = true;
      settings.inlay_hints.inline = false;
    };

    typst-preview.enable = true;
  };

  autoGroups.nvchad_lang_extras.clear = true;

  autoCmd = [
    {
      desc = "Python PEP 8 defaults, venv picker, and runner";
      group = "nvchad_lang_extras";
      event = ["FileType"];
      pattern = ["python"];
      callback = mkRaw ''
        function(event)
          vim.opt_local.tabstop = 4
          vim.opt_local.shiftwidth = 4
          vim.opt_local.softtabstop = 4
          vim.opt_local.expandtab = true
          vim.opt_local.colorcolumn = "88"

          vim.keymap.set("n", "<leader>cv", "<cmd>VenvSelect<CR>", {
            buffer = event.buf,
            desc = "Select Python Virtualenv",
          })
          vim.keymap.set("n", "<leader>cR", function()
            local file = vim.api.nvim_buf_get_name(event.buf)
            if file == "" then
              vim.notify("Save buffer before running Python script", vim.log.levels.WARN)
              return
            end
            local ok, vs = pcall(require, "venv-selector")
            local py = ok and vs.python and vs.python() or nil
            local interp = (py and py ~= "") and py or "python3"
            require("nvchad.term").runner({
              id = "langRunner",
              pos = "sp",
              cmd = vim.fn.shellescape(interp) .. " " .. vim.fn.shellescape(file),
            })
          end, {
            buffer = event.buf,
            desc = "Run Python File",
          })
        end
      '';
    }
    {
      desc = "Bash script runner, chmod +x, and syntax/ShellCheck check";
      group = "nvchad_lang_extras";
      event = ["FileType"];
      pattern = ["sh" "bash"];
      callback = mkRaw ''
        function(event)
          vim.keymap.set("n", "<leader>cR", function()
            local file = vim.api.nvim_buf_get_name(event.buf)
            if file == "" then
              vim.notify("Save buffer before running shell script", vim.log.levels.WARN)
              return
            end
            require("nvchad.term").runner({
              id = "langRunner",
              pos = "sp",
              cmd = "bash " .. vim.fn.shellescape(file),
            })
          end, {
            buffer = event.buf,
            desc = "Run Bash Script",
          })
          vim.keymap.set("n", "<leader>cx", function()
            local file = vim.api.nvim_buf_get_name(event.buf)
            local stat = file ~= "" and vim.uv.fs_stat(file) or nil
            if not stat then
              vim.notify("File does not exist on disk", vim.log.levels.WARN)
              return
            end
            local bit = require("bit")
            vim.uv.fs_chmod(file, bit.bor(stat.mode, 64))
            vim.notify("Marked executable: " .. vim.fn.fnamemodify(file, ":t"), vim.log.levels.INFO)
          end, {
            buffer = event.buf,
            desc = "Make Script Executable (chmod u+x)",
          })
          vim.keymap.set("n", "<leader>cX", function()
            local file = vim.api.nvim_buf_get_name(event.buf)
            if file == "" then
              vim.notify("Save buffer before checking shell script", vim.log.levels.WARN)
              return
            end
            local q = vim.fn.shellescape(file)
            require("nvchad.term").runner({
              id = "langRunner",
              pos = "sp",
              cmd = "bash -n " .. q .. " && shellcheck -x " .. q,
            })
          end, {
            buffer = event.buf,
            desc = "Check Script (bash -n && shellcheck)",
          })
        end
      '';
    }
    {
      desc = "Auto-chmod u+x scripts starting with a shebang on save";
      group = "nvchad_lang_extras";
      event = ["BufWritePost"];
      pattern = ["*.sh" "*.bash" "*.py"];
      callback = mkRaw ''
        function(event)
          local file = vim.api.nvim_buf_get_name(event.buf)
          if file == "" or vim.fn.executable(file) == 1 then
            return
          end
          local line1 = vim.api.nvim_buf_get_lines(event.buf, 0, 1, false)[1] or ""
          if not vim.startswith(line1, "#!") then
            return
          end
          local stat = vim.uv.fs_stat(file)
          if stat then
            local bit = require("bit")
            vim.uv.fs_chmod(file, bit.bor(stat.mode, 64))
          end
        end
      '';
    }
    {
      desc = "Nix buffer syntax and flake check runners";
      group = "nvchad_lang_extras";
      event = ["FileType"];
      pattern = ["nix"];
      callback = mkRaw ''
        function(event)
          vim.keymap.set("n", "<leader>cR", function()
            local file = vim.api.nvim_buf_get_name(event.buf)
            if file == "" then
              vim.notify("Save buffer before parsing Nix file", vim.log.levels.WARN)
              return
            end
            require("nvchad.term").runner({
              id = "langRunner",
              pos = "sp",
              cmd = "nix-instantiate --parse " .. vim.fn.shellescape(file),
            })
          end, {
            buffer = event.buf,
            desc = "Parse Nix File (nix-instantiate --parse)",
          })
          vim.keymap.set("n", "<leader>cF", function()
            require("nvchad.term").runner({
              id = "langRunner",
              pos = "sp",
              cmd = "nix flake check --no-build --no-write-lock-file",
            })
          end, {
            buffer = event.buf,
            desc = "Nix Flake Check (--no-build)",
          })
        end
      '';
    }
    {
      desc = "C/C++ switch source/header keymap";
      group = "nvchad_lang_extras";
      event = ["FileType"];
      pattern = ["c" "cpp" "objc" "objcpp"];
      callback = mkRaw ''
        function(event)
          vim.keymap.set("n", "<leader>cs", "<cmd>LspClangdSwitchSourceHeader<cr>", {
            buffer = event.buf,
            desc = "Switch Source/Header (C/C++)",
          })
        end
      '';
    }
    {
      desc = "Typst live preview keymap";
      group = "nvchad_lang_extras";
      event = ["FileType"];
      pattern = ["typst"];
      callback = mkRaw ''
        function(event)
          vim.keymap.set("n", "<leader>cp", "<cmd>TypstPreviewToggle<cr>", {
            buffer = event.buf,
            desc = "Toggle Typst Preview",
          })
        end
      '';
    }
  ];

  extraConfigLua = ''
    vim.filetype.add({
      extension = {
        bats = "bash",
      },
      pattern = {
        [".*%.sh%.in"] = "bash",
        [".*%.env%..*"] = "sh",
      },
    })
  '';

  keymaps = [
    {
      mode = "n";
      key = "<leader>cn";
      action = mkRaw "function() require('neogen').generate() end";
      options.desc = "Generate Docstring (Neogen)";
    }
  ];
}
