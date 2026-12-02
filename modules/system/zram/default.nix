{...}: {
  zramSwap = {
    enable = true;
    # 50% gives fast compressed RAM swap while preserving headroom for hibernation
    # alongside the 16 GiB NVMe swap LV.
    memoryPercent = 50;
    priority = 100;
    algorithm = "zstd";
  };

  boot.kernel.sysctl = {
    # 100 favors ZRAM without aggressively thrashing the NVMe swap LV (180 is for ZRAM-only).
    "vm.swappiness" = 100;
    "vm.watermark_boost_factor" = 0;
    "vm.watermark_scale_factor" = 125;
    "vm.page-cluster" = 0;
  };
}
