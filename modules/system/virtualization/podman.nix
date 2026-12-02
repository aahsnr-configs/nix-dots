{pkgs, ...}: {
  hardware.nvidia-container-toolkit.enable = true;

  virtualisation = {
    containers = {
      enable = true;
      registries.settings = {
        unqualified-search-registries = [
          "docker.io"
          "ghcr.io"
          "quay.io"
        ];
      };
    };
    podman = {
      enable = true;
      autoPrune.enable = true;
      defaultNetwork.settings = {
        dns_enabled = true;
      };
      dockerCompat = true;
      dockerSocket.enable = true;
    };
  };

  environment = {
    etc."distrobox/distrobox.conf".text = ''
      container_manager="podman"
      container_additional_volumes="/nix/store:/nix/store:ro /etc/profiles/per-user:/etc/profiles/per-user:ro /etc/static/profiles/per-user:/etc/static/profiles/per-user:ro"
    '';

    systemPackages = with pkgs; [
      boxbuddy
      distrobox
      docker-compose
      dive
      podman-tui
      pods
      podman-compose
      xhost
    ];
  };
}
