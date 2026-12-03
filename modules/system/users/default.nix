{pkgs, ...}: {
  users.users.ahsan = {
    isNormalUser = true;
    uid = 1000;
    linger = true;
    description = "Ahsanur Rahman";
    extraGroups = [
      "wheel"
      "audio"
      "video"
      "input"
      "i2c"
      "lp"
      "scanner"
      "networkmanager"
    ];
    shell = pkgs.zsh;
  };
  programs.zsh.enable = true;
}
