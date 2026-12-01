{pkgs, ...}: {
  users.users.ahsan = {
    isNormalUser = true;
    uid = 1000;
    description = "Ahsanur Rahman";
    extraGroups = [
      "wheel"
      "audio"
      "video"
      "input"
      "network"
      "networkmanager"
      "plugdev"
      "libvirtd"
      "mysql"
      "docker"
      "podman"
      "git"
    ];
    shell = pkgs.zsh;
    packages = with pkgs; [git];
  };
  programs.zsh.enable = true;
}
