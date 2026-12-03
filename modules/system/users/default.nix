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
      "i2c"
      "networkmanager"
      "podman"
    ];
    shell = pkgs.zsh;
  };
  programs.zsh.enable = true;
}
