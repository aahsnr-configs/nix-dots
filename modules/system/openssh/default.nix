# System-level SSH server (OpenSSH) configuration.
# Plain-English summary:
# - Listens on non-default port 47 and allows ONLY user `ahsan` (member of `wheel`) using SSH keys.
# - Password login, root login, X11/TCP/agent forwarding, and tunneling are all strictly disabled.
{...}: {
  services.openssh = {
    enable = true;
    # Port 47 is opened via CIDR-scoped, per-IP rate-limited nftables rules in
    # `modules/system/network/firewall.nix` instead of an unrestricted global allow rule.
    openFirewall = false;
    ports = [47];
    settings = {
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      PubkeyAuthentication = true;
      AllowUsers = ["ahsan"];
      AllowGroups = ["wheel"];
      UseDns = false;
      X11Forwarding = false;
      PermitRootLogin = "no";
      PermitTunnel = false;
      PermitUserEnvironment = false;
      GatewayPorts = "no";
      AllowTcpForwarding = false;
      LoginGraceTime = 30;
      ClientAliveCountMax = 2;
      LogLevel = "VERBOSE";
      MaxAuthTries = 3;
      MaxSessions = 2;
      TCPKeepAlive = false;
      AllowAgentForwarding = false;
    };
  };
}
