# Rootless Podman container runtime, Docker CLI compatibility, NVIDIA GPU passthrough, and Distrobox.
# Plain-English summary:
# - Lets you run `docker` and `docker-compose` commands backed by rootless Podman.
# - Auto-prunes old unused containers/images and configures Distrobox to mount `/nix/store` read-only.
{pkgs, ...}: {
  hardware.nvidia-container-toolkit.enable = true;

  # Rootful netavark bridges need explicit forwarding now that `filterForward = true`
  # (rootless pasta is unaffected). Return traffic is covered by conntrack.
  networking.firewall.extraForwardRules = ''
    iifname "podman*" oifname "virbr*" drop comment "isolate Podman bridges from libvirt guests"
    iifname "podman*" accept comment "rootful Podman bridge egress"
  '';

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
      xhost
    ];
  };
}
