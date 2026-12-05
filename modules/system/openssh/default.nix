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
      AuthenticationMethods = "publickey";
      AllowUsers = ["ahsan"];
      AllowGroups = ["wheel"];
      UseDns = false;
      DisableForwarding = true;
      X11Forwarding = false;
      PermitRootLogin = "no";
      PermitTunnel = false;
      PermitUserEnvironment = false;
      GatewayPorts = "no";
      AllowTcpForwarding = false;
      LoginGraceTime = 30;
      ClientAliveInterval = 300;
      ClientAliveCountMax = 2;
      LogLevel = "VERBOSE";
      MaxAuthTries = 3;
      MaxSessions = 2;
      # OpenSSH 9.8+ per-source-IP penalties (10.3+ adds `invaliduser`).
      # Keep `noauth:1s` so legitimate probes and ssh-audit do not prematurely trip `min:15s`.
      PerSourcePenalties = "crash:90s authfail:15s invaliduser:30s noauth:1s grace-exceeded:15s max:10m min:15s";
      TCPKeepAlive = false;
      AllowAgentForwarding = false;
    };
  };
}
