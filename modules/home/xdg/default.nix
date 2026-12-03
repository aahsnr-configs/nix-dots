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
        XDG_PROJECTSD_DIR = "${config.home.homeDirectory}/Projects";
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
        "svg"
        "jpeg"
        "gif"
      ];
      audio = xdgAssociations "audio" audioPlayer [
        "mp3"
        "flac"
        "wav"
        "aac"
      ];
      video = xdgAssociations "video" videoPlayer [
        "mp4"
        "avi"
        "mkv"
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
          "inode/directory" = ["thunar"];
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
