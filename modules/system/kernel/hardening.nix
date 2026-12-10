# Desktop-safe kernel, sysctl, and module-loading hardening for nix-dots.
# Preserves gaming (vm.max_map_count, SMT, full CachyOS perf), hibernation
# (kexec_load_disabled=1 instead of protectKernelImage), NVIDIA, KVM/VMs,
# Podman/NixPak/Bubblewrap user namespaces, and Windows NTFS USB drives.
{lib, ...}: let
  inherit (lib) mkDefault mkForce mkOverride;

  blacklistedModules = [
    # Obscure / unused network protocols (ProtonVPN/PIA use WireGuard/OpenVPN, not kernel ESP/RXRPC)
    "ax25"
    "netrom"
    "rose"
    "esp4"
    "esp6"
    "rxrpc"
    "dccp"
    "sctp"
    "rds"
    "tipc"
    "appletalk"
    "atm"

    # Old or rare filesystems (ntfs/ntfs3 intentionally NOT blacklisted so Windows USB drives mount)
    "adfs"
    "affs"
    "bfs"
    "befs"
    "cramfs"
    "efs"
    "exofs"
    "freevxfs"
    "hfs"
    "hpfs"
    "jfs"
    "minix"
    "nilfs2"
    "omfs"
    "qnx4"
    "qnx6"
    "sysv"
    "ufs"
  ];
in {
  boot = {
    kernelParams = [
      # Randomize page allocator freelists (negligible/zero desktop perf cost).
      "page_alloc.shuffle=1"
      # Prevent cross-cache slab merging exploits.
      "slab_nomerge"
      # Disable legacy fixed-address vsyscall page (unused by modern glibc).
      "vsyscall=none"
    ];

    kernel.sysctl = {
      # Hide kernel pointers and dmesg from unprivileged users.
      "kernel.kptr_restrict" = mkOverride 500 2;
      "kernel.dmesg_restrict" = mkDefault 1;

      # Restrict ptrace to direct children (blocks sibling credential scraping
      # while keeping IDE/gdb child debugging functional).
      "kernel.yama.ptrace_scope" = mkDefault 1;

      # Restrict kernel perf events, unprivileged eBPF, userfaultfd, and TTY line disciplines.
      # Keep BPF JIT enabled for fast seccomp/nftables/containers, hardened and locked to root.
      "kernel.perf_event_paranoid" = mkDefault 2;
      "kernel.unprivileged_bpf_disabled" = mkDefault 2;
      "net.core.bpf_jit_harden" = mkDefault 1;
      "vm.unprivileged_userfaultfd" = mkDefault 0;
      "dev.tty.ldisc_autoload" = mkDefault 0;

      # Block live kernel replacement without disabling hibernation (unlike protectKernelImage).
      "kernel.kexec_load_disabled" = mkDefault 1;

      # Enforce full ASLR, safe minimum mmap address, and no setuid coredumps.
      "kernel.randomize_va_space" = mkDefault 2;
      "vm.mmap_min_addr" = mkDefault 65536;
      "fs.suid_dumpable" = mkDefault 0;

      # Disable Magic SysRq keys by default.
      # Note: kernel.ftrace_enabled is intentionally NOT set to 0 because Linux 7.3+
      # (CachyOS kernel) returns -EOPNOTSUPP (breaking systemd-sysctl.service) and
      # sched_ext schedulers like scx_lavd rely on BPF fentry/fexit trampolines.
      "kernel.sysrq" = mkDefault 0;

      # Reinforce AppArmor path-based MAC against symlink/hardlink/FIFO aliasing tricks.
      "fs.protected_hardlinks" = mkDefault 1;
      "fs.protected_symlinks" = mkDefault 1;
      "fs.protected_fifos" = mkDefault 2;
      "fs.protected_regular" = mkDefault 2;

      ## TCP & ICMP hardening
      "net.ipv4.icmp_ignore_bogus_error_responses" = mkDefault 1;
      "net.ipv4.icmp_echo_ignore_broadcasts" = mkDefault 1;
      # Loose reverse-path filtering (matches networking.firewall.checkReversePath = "loose").
      "net.ipv4.conf.default.rp_filter" = mkDefault 2;
      "net.ipv4.conf.all.rp_filter" = mkDefault 2;
      # Refuse IP source routing and ICMP redirects (we are not a router).
      "net.ipv4.conf.all.accept_source_route" = mkDefault 0;
      "net.ipv4.conf.default.accept_source_route" = mkDefault 0;
      "net.ipv6.conf.all.accept_source_route" = mkDefault 0;
      "net.ipv6.conf.default.accept_source_route" = mkDefault 0;
      # Prefer temporary RFC 4941/8981 IPv6 privacy addresses for outbound connections.
      "net.ipv6.conf.all.use_tempaddr" = mkDefault 2;
      "net.ipv6.conf.default.use_tempaddr" = mkDefault 2;
      "net.ipv4.conf.all.send_redirects" = mkDefault 0;
      "net.ipv4.conf.default.send_redirects" = mkDefault 0;
      "net.ipv4.conf.all.accept_redirects" = mkDefault 0;
      "net.ipv4.conf.default.accept_redirects" = mkDefault 0;
      "net.ipv4.conf.all.secure_redirects" = mkDefault 0;
      "net.ipv4.conf.default.secure_redirects" = mkDefault 0;
      "net.ipv6.conf.all.accept_redirects" = mkDefault 0;
      "net.ipv6.conf.default.accept_redirects" = mkDefault 0;
      # Protect against SYN floods and TIME-WAIT assassination.
      "net.ipv4.tcp_syncookies" = mkDefault 1;
      "net.ipv4.tcp_rfc1337" = mkDefault 1;

      ## TCP & gaming performance
      "net.ipv4.tcp_fastopen" = mkDefault 3;
      "net.ipv4.tcp_congestion_control" = mkDefault "bbr";
      "net.core.default_qdisc" = mkDefault "cake";
      "vm.max_map_count" = mkForce 2147483642;
    };

    blacklistedKernelModules = blacklistedModules;
    # Enforce hard module-load blocking even when explicitly requested or pulled in as a dependency.
    extraModprobeConfig = lib.concatMapStringsSep "\n" (m: "install ${m} /bin/false") blacklistedModules;
  };
}
