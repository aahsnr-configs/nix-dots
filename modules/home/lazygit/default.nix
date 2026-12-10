# Lazygit terminal Git UI configuration (updated for lazygit 0.66.3 schema).
# Plain-English summary:
# - Uses your Nixvim `nvim` from PATH (instead of bare unconfigured nixpkgs neovim) and Wayland clipboard.
# - Quotes all custom command placeholders (`| quote`) and moves custom chords to Alt+key so they
#   never collide with built-in push (`P`), open PR (`o`), stash menu (`S`), or tag (`T`).
{...}: {
  programs.lazygit = {
    enable = true;
    settings = {
      gui = {
        scrollHeight = 2;
        scrollPastBottom = true;
        mouseEvents = true;
        skipDiscardChangeWarning = false;
        skipStashWarning = false;
        showFileTree = true;
        showListFooter = true;
        showRandomTip = true;
        showBranchCommitHash = true;
        showBottomLine = true;
        showPanelJumps = true;
        showCommandLog = true;
        nerdFontsVersion = "3";
        commitLength.show = true;
        splitDiff = "auto";
        border = "rounded";
        animateExpansion = true;
      };
      os = {
        editPreset = "nvim";
        open = "xdg-open {{filename}}";
        openLink = "xdg-open {{link}}";
        copyToClipboardCmd = "wl-copy -- {{text}}";
        readFromClipboardCmd = "wl-paste";
      };
      keybinding = {
        universal = {
          quit = "q";
          "return" = "<esc>";
          quitWithoutChangingDirectory = "Q";
          togglePanel = "<tab>";
          prevItem = "k";
          nextItem = "j";
          prevPage = "<c-u>";
          nextPage = "<c-d>";
          gotoTop = "<home>";
          gotoBottom = "<end>";
          prevBlock = "h";
          nextBlock = "l";
          nextTab = "]";
          prevTab = "[";
          undo = "z";
          redo = "<c-z>";
          filteringMenu = "<c-s>";
          diffingMenu = "W";
          copyToClipboard = "<c-y>";
          openRecentRepos = "<c-r>";
        };
        files = {
          commitChanges = "c";
          commitChangesWithoutHook = "C";
          amendLastCommit = "A";
          commitChangesWithEditor = "<c-o>";
          confirmDiscard = "x";
          ignoreFile = "i";
          refreshFiles = "r";
          stashAllChanges = "s";
          viewStashOptions = "S";
          toggleStagedAll = "a";
          viewResetOptions = "D";
          fetch = "f";
        };
        branches = {
          createPullRequest = "o";
          forceCheckoutBranch = "F";
          rebaseBranch = "r";
          renameBranch = "R";
          mergeIntoCurrentBranch = "m";
          fastForward = "f";
          setUpstream = "u";
        };
        commits = {
          squashDown = "s";
          renameCommit = "r";
          renameCommitWithEditor = "R";
          viewResetOptions = "g";
          markCommitAsFixup = "f";
          createFixupCommit = "F";
          squashAboveCommits = "S";
          moveDownCommit = "<c-j>";
          moveUpCommit = "<c-k>";
          amendToCommit = "A";
          pickCommit = "p";
          revertCommit = "t";
          cherryPickCopy = "c";
          pasteCommits = "v";
          tagCommit = "T";
          checkoutCommit = "<space>";
          openInBrowser = "o";
          startInteractiveRebase = "i";
        };
        stash = {
          popStash = "g";
          renameStash = "r";
          applyStash = "a";
          dropStash = "d";
        };
      };
      customCommands = [
        {
          key = "E";
          command = "git commit --amend --no-edit";
          context = "commits";
          description = "Amend commit without editing message";
        }
        {
          key = "n";
          command = "nvim {{.SelectedFile.Name | quote}}";
          context = "files";
          description = "Open file in Neovim";
          output = "terminal";
        }
        {
          key = "<a-t>";
          command = ''nvim -c "lua require(\"telescope.builtin\").git_files()"'';
          context = "global";
          description = "Open Neovim with Telescope git files";
          output = "terminal";
        }
        {
          key = "<a-p>";
          command = "git push --force-with-lease";
          context = "localBranches";
          description = "Force push current branch with lease (safer)";
        }
        {
          key = "<a-s>";
          command = "git stash push -m {{.Form.Message | quote}}";
          context = "files";
          description = "Stash with custom message";
          prompts = [
            {
              type = "input";
              key = "Message";
              title = "Stash Message";
              initialValue = "WIP: ";
            }
          ];
        }
        {
          key = "<a-o>";
          command = "nvim .";
          context = "global";
          description = "Open current repository in Neovim";
          output = "terminal";
        }
        {
          key = "N";
          command = "git checkout -b {{.Form.BranchName | quote}}";
          context = "localBranches";
          description = "Create new branch";
          prompts = [
            {
              type = "input";
              key = "BranchName";
              title = "Branch Name";
              initialValue = "feature/";
            }
          ];
        }
      ];
    };
  };
}
