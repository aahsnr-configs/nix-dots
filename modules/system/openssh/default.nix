{...}: {
  services.openssh = {
    enable = true;
    ports = [47];
    settings = {
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      AllowUsers = ["ahsan"];
      AllowGroups = ["wheel"];
      UseDns = false;
      X11Forwarding = false;
      PermitRootLogin = "no";
      AllowTcpForwarding = false;
      ClientAliveCountMax = 2;
      LogLevel = "VERBOSE";
      MaxAuthTries = 3;
      MaxSessions = 2;
      TCPKeepAlive = false;
      AllowAgentForwarding = false;
    };
  };
}
