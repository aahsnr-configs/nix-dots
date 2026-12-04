# XDG base directories, custom user folders, and default applications per file type (MIME).
# Plain-English summary:
# - Moves XDG caches under ~/.local/cache (so AppArmor & cleanup rules match cleanly).
# - Sets default apps: imv for images, mpv for audio/video, Brave for web/PDF, Luciole for folders.
{config, ...}: {
  xdg = {
    enable = true;
    cacheHome = config.home.homeDirectory + "/.local/cache";
    userDirs = {
      enable = true;
      createDirectories = true;
      extraConfig = {
        XDG_DEV_DIR = "${config.home.homeDirectory}/Dev";
        XDG_TMP_DIR = "${config.home.homeDirectory}/Tmp";
        XDG_GIT_DIR = "${config.home.homeDirectory}/Git";
        XDG_PROJECTS_DIR = "${config.home.homeDirectory}/Projects";
        XDG_SCREENSHOTS_DIR = "${config.xdg.userDirs.pictures}/Screenshots";
        XDG_WALLPAPERS_DIR = "${config.xdg.userDirs.pictures}/Wallpapers";
      };
    };
    mimeApps = let
      imageViewer = ["imv"];
      audioPlayer = ["mpv"];
      videoPlayer = ["mpv"];
      webBrowser = ["brave"];

      xdgAssociations = type: program: list:
        builtins.listToAttrs (
          map (e: {
            name = "${type}/${e}";
            value = program;
          })
          list
        );

      image = xdgAssociations "image" imageViewer [
        "png"
        "svg+xml"
        "jpeg"
        "gif"
        "webp"
        "avif"
      ];
      audio = xdgAssociations "audio" audioPlayer [
        "mpeg"
        "flac"
        "wav"
        "aac"
        "ogg"
      ];
      video = xdgAssociations "video" videoPlayer [
        "mp4"
        "webm"
        "x-msvideo"
        "x-matroska"
      ];
      browser =
        (xdgAssociations "application" webBrowser [
          "pdf"
          "json"
          "x-extension-htm"
          "x-extension-html"
          "x-extension-shtml"
          "x-extension-xht"
          "x-extension-xhtml"
        ])
        // (xdgAssociations "x-scheme-handler" webBrowser [
          "about"
          "ftp"
          "http"
          "https"
          "unknown"
        ]);

      zoom = xdgAssociations "x-scheme-handler" ["Zoom"] [
        "zoommtg"
        "zoomus"
      ];

      # XDG MIME types
      associations = builtins.mapAttrs (_: v: (map (e: "${e}.desktop") v)) (
        {
          "text/html" = webBrowser;
          "text/plain" = ["codium"];
          "inode/directory" = ["dev.noctalia.luciole"];
        }
        // image
        // audio
        // video
        // browser
        // zoom
      );
    in {
      enable = true;
      defaultApplications = associations;
    };
  };
}
