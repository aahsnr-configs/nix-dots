# Schizofox (hardened Firefox) Home Manager module.
# Plain-English summary:
# - Enables Schizofox's outer bwrap sandbox on AMD-iGPU hosts (`zephyrus`) while
#   disabling it only on NVIDIA-primary desktops (`aevora`) where the upstream wrapper
#   omits NVIDIA device nodes on Wayland (Firefox's internal sandboxes stay active).
{
  inputs,
  osConfig ? null,
  ...
}: let
  isNvidiaPrimary =
    osConfig
    != null
    && builtins.elem "nvidia" (osConfig.services.xserver.videoDrivers or [])
    && !(osConfig.hardware.nvidia.powerManagement.finegrained or false);
in {
  imports = [
    inputs.schizofox.homeManagerModules.default
  ];

  programs.schizofox = {
    enable = true;
    security.sandbox.enable = !isNvidiaPrimary;
  };

  # programs.schizofox = {
  #   enable = true;
  #
  #   theme = {
  #     colors = {
  #       background-darker = "181825";
  #       background = "1e1e2e";
  #       foreground = "cdd6f4";
  #     };
  #
  #     font = "Lexend";
  #
  #     extraUserChrome = ''
  #       body {
  #         color: red !important;
  #       }
  #     '';
  #   };
  #
  #   search = {
  #     defaultSearchEngine = "Brave";
  #     removeEngines = ["Google" "Bing" "Amazon.com" "eBay" "Twitter" "Wikipedia"];
  #     searxUrl = "https://searx.be";
  #     searxQuery = "https://searx.be/search?q={searchTerms}&categories=general";
  #     addEngines = [
  #       {
  #         Name = "Etherscan";
  #         Description = "Checking balances";
  #         Alias = "!eth";
  #         Method = "GET";
  #         URLTemplate = "https://etherscan.io/search?f=0&q={searchTerms}";
  #       }
  #     ];
  #   };
  #
  #   security = {
  #     sanitizeOnShutdown.enable = true;
  #     sandbox.enable = true;
  #     userAgent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64; rv:106.0) Gecko/20100101 Firefox/106.0";
  #   };
  #
  #   misc = {
  #     drmFix = true;
  #     disableWebgl = false;
  #     startPageURL = "file://${builtins.readFile ./startpage.html}";
  #     contextMenu.enable = true;
  #   };
  #
  #   extensions = {
  #     simplefox.enable = true;
  #     darkreader.enable = true;
  #
  #     extraExtensions = {
  #       "webextension@metamask.io".install_url = "https://addons.mozilla.org/firefox/downloads/latest/ether-metamask/latest.xpi";
  #     };
  #   };
  #
  #   bookmarks = [
  #     {
  #       Title = "Example";
  #       URL = "https://example.com";
  #       Favicon = "https://example.com/favicon.ico";
  #       Placement = "toolbar";
  #       Folder = "FolderName";
  #     }
  #   ];
  #
  # }
}
