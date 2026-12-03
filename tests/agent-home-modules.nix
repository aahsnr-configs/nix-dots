let
  system = "x86_64-linux";
  llmPackages = builtins.listToAttrs (map (name: {
      inherit name;
      value = name;
    }) [
      "kilocode-cli"
      "gemini-cli"
      "t3code-desktop"
      "zcode"
      "plannotator"
      "nono"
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
  };
  pkgs.stdenv.hostPlatform.system = system;
  antigravityModule = import ../modules/home/antigravity/default.nix {inherit inputs pkgs;};
  llmAgentsModule = import ../modules/home/llm-agents/default.nix {inherit inputs pkgs;};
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
    "gemini-cli"
    "t3code-desktop"
    "zcode"
    "plannotator"
    "nono"
    "pdfvision"
    "rtk"
  ]; true
