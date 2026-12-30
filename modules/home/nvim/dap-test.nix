# Debugging (nvim-dap, dap-ui, dap-virtual-text, dap-python, lldb-dap) and testing (neotest
# with python, bash, and ctest adapters) layered on top of NvChad v2.5.
{
  lib,
  pkgs,
  ...
}: let
  mkRaw = lib.nixvim.mkRaw;

  cCppDapConfigs = [
    {
      type = "lldb";
      request = "launch";
      name = "Launch file";
      program = mkRaw ''
        function()
          return vim.fn.input("Path to executable: ", vim.fn.getcwd() .. "/", "file")
        end
      '';
      cwd = "\${workspaceFolder}";
      stopOnEntry = false;
    }
    {
      type = "lldb";
      request = "attach";
      name = "Attach to process";
      pid = mkRaw "require('dap.utils').pick_process";
      cwd = "\${workspaceFolder}";
    }
  ];
in {
  plugins = {
    dap = {
      enable = true;
      signs = {
        dapStopped = {
          text = "󰁕 ";
          texthl = "DiagnosticWarn";
          linehl = "DapStoppedLine";
        };
        dapBreakpoint = {
          text = " ";
          texthl = "DiagnosticInfo";
        };
        dapBreakpointCondition = {
          text = " ";
          texthl = "DiagnosticInfo";
        };
        dapBreakpointRejected = {
          text = " ";
          texthl = "DiagnosticError";
        };
        dapLogPoint = {
          text = ".>";
          texthl = "DiagnosticInfo";
        };
      };
      adapters.executables.lldb = {
        command = "${pkgs.lldb}/bin/lldb-dap";
      };
      configurations = {
        c = cCppDapConfigs;
        cpp = cCppDapConfigs;
      };
    };

    dap-ui = {
      enable = true;
      luaConfig.post = ''
        do
          local dap, dapui = require("dap"), require("dapui")
          dap.listeners.after.event_initialized["dapui_config"] = function()
            dapui.open({})
          end
          dap.listeners.before.event_terminated["dapui_config"] = function()
            dapui.close({})
          end
          dap.listeners.before.event_exited["dapui_config"] = function()
            dapui.close({})
          end
        end
      '';
    };

    dap-virtual-text.enable = true;
    dap-python = {
      enable = true;
      testRunner = "pytest";
    };

    neotest = {
      enable = true;
      adapters = {
        bash.enable = true;
        ctest.enable = true;
        python = {
          enable = true;
          settings = {
            dap.justMyCode = false;
            runner = "pytest";
          };
        };
      };
      settings = {
        status.virtual_text = true;
        output.open_on_run = true;
        quickfix.open = mkRaw ''
          function()
            require("trouble").open({ mode = "quickfix", focus = false })
          end
        '';
      };
    };
  };

  keymaps = [
    # DAP (`<leader>d*`; `<leader>ds` is kept for NvChad's diagnostic loclist)
    {
      mode = "n";
      key = "<leader>dB";
      action = mkRaw "function() require('dap').set_breakpoint(vim.fn.input('Breakpoint condition: ')) end";
      options.desc = "Breakpoint Condition";
    }
    {
      mode = "n";
      key = "<leader>db";
      action = mkRaw "function() require('dap').toggle_breakpoint() end";
      options.desc = "Toggle Breakpoint";
    }
    {
      mode = "n";
      key = "<leader>dc";
      action = mkRaw "function() require('dap').continue() end";
      options.desc = "Run/Continue";
    }
    {
      mode = "n";
      key = "<leader>dC";
      action = mkRaw "function() require('dap').run_to_cursor() end";
      options.desc = "Run to Cursor";
    }
    {
      mode = "n";
      key = "<leader>dg";
      action = mkRaw "function() require('dap').goto_() end";
      options.desc = "Go to Line (No Execute)";
    }
    {
      mode = "n";
      key = "<leader>di";
      action = mkRaw "function() require('dap').step_into() end";
      options.desc = "Step Into";
    }
    {
      mode = "n";
      key = "<leader>dj";
      action = mkRaw "function() require('dap').down() end";
      options.desc = "Down";
    }
    {
      mode = "n";
      key = "<leader>dk";
      action = mkRaw "function() require('dap').up() end";
      options.desc = "Up";
    }
    {
      mode = "n";
      key = "<leader>dl";
      action = mkRaw "function() require('dap').run_last() end";
      options.desc = "Run Last";
    }
    {
      mode = "n";
      key = "<leader>do";
      action = mkRaw "function() require('dap').step_out() end";
      options.desc = "Step Out";
    }
    {
      mode = "n";
      key = "<leader>dO";
      action = mkRaw "function() require('dap').step_over() end";
      options.desc = "Step Over";
    }
    {
      mode = "n";
      key = "<leader>dP";
      action = mkRaw "function() require('dap').pause() end";
      options.desc = "Pause";
    }
    {
      mode = "n";
      key = "<leader>dr";
      action = mkRaw "function() require('dap').repl.toggle() end";
      options.desc = "Toggle REPL";
    }
    {
      mode = "n";
      key = "<leader>dS";
      action = mkRaw "function() require('dap').session() end";
      options.desc = "Session";
    }
    {
      mode = "n";
      key = "<leader>dt";
      action = mkRaw "function() require('dap').terminate() end";
      options.desc = "Terminate";
    }
    {
      mode = "n";
      key = "<leader>dw";
      action = mkRaw "function() require('dap.ui.widgets').hover() end";
      options.desc = "Widgets";
    }
    {
      mode = "n";
      key = "<leader>du";
      action = mkRaw "function() require('dapui').toggle({}) end";
      options.desc = "Dap UI";
    }
    {
      mode = ["n" "x"];
      key = "<leader>de";
      action = mkRaw "function() require('dapui').eval() end";
      options.desc = "Eval";
    }
    {
      mode = "n";
      key = "<leader>dm";
      action = mkRaw "function() require('dap-python').test_method() end";
      options.desc = "Debug Python Test Method";
    }
    {
      mode = "n";
      key = "<leader>dM";
      action = mkRaw "function() require('dap-python').test_class() end";
      options.desc = "Debug Python Test Class";
    }
    {
      mode = "v";
      key = "<leader>dv";
      action = mkRaw "function() require('dap-python').debug_selection() end";
      options.desc = "Debug Python Selection";
    }

    # Neotest (LazyVim `<leader>t*`)
    {
      mode = "n";
      key = "<leader>tt";
      action = mkRaw "function() require('neotest').run.run(vim.fn.expand('%')) end";
      options.desc = "Run File (Neotest)";
    }
    {
      mode = "n";
      key = "<leader>tT";
      action = mkRaw "function() require('neotest').run.run(vim.uv.cwd()) end";
      options.desc = "Run All Test Files (Neotest)";
    }
    {
      mode = "n";
      key = "<leader>tr";
      action = mkRaw "function() require('neotest').run.run() end";
      options.desc = "Run Nearest (Neotest)";
    }
    {
      mode = "n";
      key = "<leader>tl";
      action = mkRaw "function() require('neotest').run.run_last() end";
      options.desc = "Run Last (Neotest)";
    }
    {
      mode = "n";
      key = "<leader>ts";
      action = mkRaw "function() require('neotest').summary.toggle() end";
      options.desc = "Toggle Summary (Neotest)";
    }
    {
      mode = "n";
      key = "<leader>to";
      action = mkRaw "function() require('neotest').output.open({ enter = true, auto_close = true }) end";
      options.desc = "Show Output (Neotest)";
    }
    {
      mode = "n";
      key = "<leader>tO";
      action = mkRaw "function() require('neotest').output_panel.toggle() end";
      options.desc = "Toggle Output Panel (Neotest)";
    }
    {
      mode = "n";
      key = "<leader>tS";
      action = mkRaw "function() require('neotest').run.stop() end";
      options.desc = "Stop (Neotest)";
    }
    {
      mode = "n";
      key = "<leader>tw";
      action = mkRaw "function() require('neotest').watch.toggle(vim.fn.expand('%')) end";
      options.desc = "Toggle Watch (Neotest)";
    }
    {
      mode = "n";
      key = "<leader>td";
      action = mkRaw "function() require('neotest').run.run({ strategy = 'dap' }) end";
      options.desc = "Debug Nearest (Neotest)";
    }
  ];
}
