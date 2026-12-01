# Task: Write a Nixvim Configuration as a Home Manager Module

## Goal

Write a Neovim configuration from scratch using Nixvim, packaged as a home-manager module. The configuration is a starting point that I will extend later, so keep it minimal, modular, and easy to read.

## Output Location

Create the module in `./modules/home/nvim/`, with `default.nix` as the entry point. You may split the configuration into additional files if that improves clarity. Before writing anything, read a few existing modules in `./modules/home/` and follow their conventions.

## Hard Rules

1. Express every line of configuration as Nix, using Nixvim's typed options (for example `plugins.<name>.settings`, `opts`, `globals`, `keymaps`, and `autoCmd`).
2. Do not use `extraConfigLuaPre`, `extraConfigLua`, or `xdg.configFile`.
3. Do not use any other option that injects raw code, such as `extraConfigLuaPost`, `extraConfigVim`, `extraConfigVimPre`, `extraConfigVimPost`, `extraFiles`, a plugin's `luaConfig.pre` or `luaConfig.post`, or `__raw`/`mkRaw`. If no typed option exists for something you need, stop and ask me before using one of these.
4. Do not guess or rely on memory. Verify every option, plugin name, and attribute path against the Nixvim documentation, and cite the documentation page for each one. If you cannot find something in the documentation, say so instead of inventing it.
5. Do not add anything that the sources below do not justify, unless I approve it first (see "Approval Gate").

## Research Tools

Use Keenable for all research:

- `search_web_pages` and `fetch_page_content` (Keenable Web Search) for finding and reading web pages, documentation, and repositories.
- `select` (Keenable SELECT) for structured comparisons across many pages, such as collecting the last-commit date of every example repository.

## Workflow

Complete the steps in order.

### Step 1: Read kickstart.nvim

Read every file in <https://github.com/nvim-lua/kickstart.nvim> on its current default branch, and record the commit SHA you read. The upstream layout changes over time, so do not assume an older structure.

Summarize what the configuration sets up (options, keymaps, autocommands, and plugins). This summary is the baseline that you will translate to Nixvim.

Some parts of kickstart.nvim do not apply to Nixvim: the plugin-manager bootstrap (lazy.nvim or `vim.pack`) and Mason. Nixvim manages plugins, and LSP servers and tools should come from Nix packages.

### Step 2: Read the Nixvim Documentation

Read the relevant parts of <https://nix-community.github.io/nixvim/>. The full documentation is very large (its generated table of contents alone is about 400,000 characters), so scope your reading as follows:

- Read in full: Installation, FAQ, Lazy Loading, the home-manager platform page, the top-level Neovim Options, and the `lib.nixvim` functions.
- Read the page for a given plugin only if that plugin is needed for the kickstart baseline or for an approved addition.
- Use the documentation version that matches the Nixvim input in my flake (stable branch or unstable). If you cannot tell which it is, ask me.

### Step 3: Review the Community Examples

Open <https://nix-community.github.io/nixvim/user-guide/config-examples.html> and review every configuration listed there, applying these filters:

- Exclude the `JMartJonesy/kickstart.nixvim` entry, because it is an older kickstart port.
- Include only configurations whose most recent commit falls within the last six months. Calculate the cutoff date from today's date at run time, and take the commit dates from each repository's commit history.
- If you cannot verify a repository's last-commit date, exclude it and list it as unverified. Do not assume.
- Some entries link to a subfolder of a larger repository, and some are hosted outside GitHub (for example, on Codeberg). Handle each one accordingly.

Report which configurations you included, which you excluded, and why.

### Step 4: Approval Gate

The examples may contain features or plugins that go beyond the kickstart baseline and could be useful to me. Do not add any of them on your own.

Before writing any code, give me a numbered list of proposed additions. For each one, state what it is, which example it came from, why it would help, and what complexity it adds. Then wait for my approval. Anything I do not approve stays out of the configuration.

### Step 5: Write the Module

After I respond, write the module in `./modules/home/nvim/`. Translate the kickstart baseline, plus any approved additions, into pure Nixvim options. Add brief comments that explain the intent of each section and mark the places where I am likely to extend the configuration.

### Step 6: Verify and Report

- Build or evaluate the configuration if the tooling is available (for example, `home-manager build` or `nix flake check`), and report the exact result. If you cannot run it, say so.
- Provide a table of every option and plugin you used, with the URL of its Nixvim documentation page.
- Confirm that every hard rule was followed, and list any exceptions that I approved.
- List anything that you were unsure about or could not verify.
