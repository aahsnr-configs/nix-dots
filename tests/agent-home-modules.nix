let
  system = "x86_64-linux";
  llmPackages = builtins.listToAttrs (map (name: {
      inherit name;
      value = name;
    }) [
      "kilocode-cli"
      "opencode2"
      "oh-my-opencode"
      "t3code-desktop"
      "zcode"
      "plannotator"
      "nono"
      "skills"
      "pdfvision"
      "rtk"
    ]);
  inputs = {
    antigravity-nix.packages.${system} = {
      google-antigravity = "antigravity-app";
      google-antigravity-ide = "antigravity-ide";
      google-antigravity-cli = "antigravity-cli";
    };
    llm-agents-nix.packages.${system} = llmPackages;
    ponytail = "/inputs/ponytail";
    caveman = "/inputs/caveman";
    superpowers = "/inputs/superpowers";
    agy-fast = "/inputs/agy-fast";
  };
  pkgs.stdenv.hostPlatform.system = system;
  antigravityModule = import ../modules/home/antigravity/default.nix {inherit inputs pkgs;};
  llmAgentsModule = import ../modules/home/llm-agents/default.nix {inherit inputs pkgs;};
  pluginsModule = import ../modules/home/antigravity/plugins.nix {inherit inputs pkgs;};
  pluginFiles = pluginsModule.home.file;
  pluginRoot = ".gemini/config/plugins";
in
  assert antigravityModule.home.packages
  == [
    "antigravity-app"
    "antigravity-ide"
    "antigravity-cli"
  ];
  assert llmAgentsModule.home.packages
  == map (name: name) [
    "kilocode-cli"
    "opencode2"
    "oh-my-opencode"
    "t3code-desktop"
    "zcode"
    "plannotator"
    "nono"
    "skills"
    "pdfvision"
    "rtk"
  ];
  assert builtins.hasAttr "${pluginRoot}/ponytail" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/caveman/plugin.json" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/caveman/agents" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/caveman/assets" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/caveman/skills" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/caveman/rules/AGENTS.md" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/superpowers" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/agy-fast" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/rtk/plugin.json" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/rtk/rules/AGENTS.md" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/pdfvision/plugin.json" pluginFiles;
  assert builtins.hasAttr "${pluginRoot}/pdfvision/mcp_config.json" pluginFiles;
  assert !(builtins.hasAttr ".gemini/config/mcp_config.json" pluginFiles);
  assert pluginsModule.home.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert pluginFiles."${pluginRoot}/ponytail".source == "/inputs/ponytail";
  assert pluginFiles."${pluginRoot}/superpowers".source == "/inputs/superpowers";
  assert pluginFiles."${pluginRoot}/agy-fast".source == "/inputs/agy-fast";
  assert (builtins.fromJSON pluginFiles."${pluginRoot}/caveman/plugin.json".text).name
  == "caveman";
  assert pluginFiles."${pluginRoot}/caveman/skills".source
  == "/inputs/caveman/plugins/caveman/skills";
  assert pluginFiles."${pluginRoot}/caveman/agents".source
  == "/inputs/caveman/plugins/caveman/agents";
  assert pluginFiles."${pluginRoot}/caveman/assets".source
  == "/inputs/caveman/plugins/caveman/assets";
  assert pluginFiles."${pluginRoot}/caveman/rules/AGENTS.md".source
  == "/inputs/caveman/src/rules/caveman-activate.md";
  assert pluginFiles."${pluginRoot}/rtk/rules/AGENTS.md".source
  == "rtk/libexec/rtk/hooks/antigravity/rules.md";
  assert (builtins.fromJSON pluginFiles."${pluginRoot}/pdfvision/mcp_config.json".text)
  .mcpServers.pdfvision.command
  == "pdfvision/bin/pdfvision";
  assert (builtins.fromJSON pluginFiles."${pluginRoot}/pdfvision/mcp_config.json".text)
  .mcpServers.pdfvision.args
  == ["mcp"]; true
