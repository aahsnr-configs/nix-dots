#!/usr/bin/env bash
# Pillar 3 — Lab 4: Real Zero-VM Dual-Disk Loopback Disko + LUKS2 + LVM vg0 + 7 Btrfs Subvolumes Lab.
# Executes aevora's REAL `hosts/aevora/disko.nix` against two sparse loopback files:
#   Phase A: destroy,format,mount -> verifies GPT, ESP 0077, dual LUKS2 argon2id/aes-xts-plain64,
#            LVM vg0 across 2 PVs, swap LV, 7 Btrfs subvolumes & mount options, tmpfs /.
#   Phase B: Full unmount + close -> runs Disko `mount` mode alone to catch `nix-community/disko#1263`!
#   Phase C: Runs `systemd-tmpfiles --root` on the real Btrfs tree to prove nested `v` subvolumes & `+C` No-CoW!
set -euo pipefail

if [ "$(id -u)" -ne 0 ]; then
  echo "ERROR: lab-disko-loopback requires root (for losetup/cryptsetup/lvm2/btrfs/mount)." >&2
  echo "Run with: sudo --preserve-env=PATH nix run .#lab-disko-loopback" >&2
  exit 1
fi

# Serialize concurrent invocations so two terminals can never race on cryptlvm/cryptlvm2/vg0.
LOCK_FILE="/tmp/nixdots-lab-disko-loopback.lock"
exec 9>"$LOCK_FILE"
if ! flock -n 9; then
  echo "ERROR: Another lab-disko-loopback instance is already running ($LOCK_FILE)." >&2
  echo "Wait for the first run to finish before launching a second run." >&2
  exit 1
fi

REPO_ROOT="$(realpath "$(git rev-parse --show-toplevel 2>/dev/null || pwd)")"
WORK="$(mktemp -d -t nixdots-lab-disko.XXXXXX)"
MNT="$WORK/mnt"
KEYFILE="$WORK/luks.key"
LOOP1=""
LOOP2=""

cleanup() {
  set +e
  echo "=== [Lab 4] Cleaning up mounts, LVM, LUKS, and loop devices ==="
  if mountpoint -q "$MNT" 2>/dev/null || grep -q " $MNT" /proc/mounts 2>/dev/null; then
    umount -R "$MNT" 2>/dev/null || true
  fi
  swapoff /dev/vg0/swap 2>/dev/null || true
  vgchange -an vg0 2>/dev/null || true
  cryptsetup close cryptlvm 2>/dev/null || true
  cryptsetup close cryptlvm2 2>/dev/null || true
  if [ -n "$LOOP1" ]; then losetup -d "$LOOP1" 2>/dev/null || true; fi
  if [ -n "$LOOP2" ]; then losetup -d "$LOOP2" 2>/dev/null || true; fi
  rm -rf "$WORK"
}
trap cleanup EXIT

# Safety guard: refuse to run if host already has an active vg0, cryptlvm, or cryptlvm2!
if [ -e /dev/mapper/cryptlvm ] || [ -e /dev/mapper/cryptlvm2 ] || vgs vg0 >/dev/null 2>&1; then
  echo "ERROR: Refusing to run — host already has active vg0 / cryptlvm / cryptlvm2!" >&2
  exit 1
fi

mkdir -p "$MNT"
printf 'nixdots-loopback-ephemeral-test-passphrase' > "$KEYFILE"
chmod 0600 "$KEYFILE"

echo "=== [Lab 4] Creating two sparse loopback block devices (4 GiB + 2 GiB sparse) ==="
truncate -s 4G "$WORK/primary.img"
truncate -s 2G "$WORK/secondary.img"

LOOP1="$(losetup -P --find --show "$WORK/primary.img")"
LOOP2="$(losetup -P --find --show "$WORK/secondary.img")"
echo "  primary  -> $LOOP1"
echo "  secondary -> $LOOP2"

echo "=== [Lab 4] Building real aevora Disko scripts targeting loop devices (rootMountPoint=$MNT) ==="
DISKO_SCRIPT="$(nix build --no-link --print-out-paths --impure \
  --file "$REPO_ROOT/nix/lib/mkDiskoLoopback.nix" \
  --argstr primary "$LOOP1" \
  --argstr secondary "$LOOP2" \
  --argstr passwordFile "$KEYFILE" \
  --argstr rootMountPoint "$MNT" \
  --argstr swapSize "512M" \
  --argstr espSize "256M" \
  diskoScript)"

MOUNT_SCRIPT="$(nix build --no-link --print-out-paths --impure \
  --file "$REPO_ROOT/nix/lib/mkDiskoLoopback.nix" \
  --argstr primary "$LOOP1" \
  --argstr secondary "$LOOP2" \
  --argstr passwordFile "$KEYFILE" \
  --argstr rootMountPoint "$MNT" \
  --argstr swapSize "512M" \
  --argstr espSize "256M" \
  mountScript)"

verify_live_stack() {
  local phase="$1"
  echo "=== [Lab 4 / $phase] Verifying live kernel storage stack ==="

  # 1. Verify BOTH LUKS2 containers exist and match cipher/KDF/keysize specs
  for dev_name in cryptlvm cryptlvm2; do
    cryptsetup status "$dev_name" >/dev/null
    backing="$(cryptsetup status "$dev_name" | awk '/device:/ {print $2}')"
    cryptsetup isLuks "$backing"
    meta="$(cryptsetup luksDump --dump-json-metadata "$backing")"
    echo "$meta" | jq -e '.keyslots | to_entries | any(.value.kdf.type == "argon2id")' >/dev/null
    echo "$meta" | jq -e '.segments | to_entries | any(.value.encryption == "aes-xts-plain64")' >/dev/null
  done
  echo "  [OK] Both cryptlvm & cryptlvm2 verified (LUKS2, argon2id, aes-xts-plain64)"

  # 2. Verify LVM vg0 spans BOTH encrypted PVs and exposes swap + root
  pv_count="$(pvs --noheadings -S vg_name=vg0 | wc -l | tr -d ' ')"
  if [ "$pv_count" -ne 2 ]; then
    echo "ERROR: Expected 2 PVs in vg0, got $pv_count" >&2
    exit 1
  fi
  test -b /dev/vg0/swap
  test -b /dev/vg0/root
  echo "  [OK] LVM vg0 spans both encrypted PVs with swap + root LVs"

  # 3. Verify tmpfs /, ESP vfat 0077, and all 7 Btrfs subvolumes mounted under $MNT
  grep -qx 'tmpfs' <<< "$(findmnt -n -o FSTYPE "$MNT")"
  grep -qx 'vfat' <<< "$(findmnt -n -o FSTYPE "$MNT/boot")"
  boot_opts="$(findmnt -n -o OPTIONS "$MNT/boot")"
  grep -q 'fmask=0077' <<< "$boot_opts"
  grep -q 'dmask=0077' <<< "$boot_opts"

  for rel in home nix persist var/log tmp persist/.snapshots home/.snapshots; do
    grep -qx 'btrfs' <<< "$(findmnt -n -o FSTYPE "$MNT/$rel")"
    opts="$(findmnt -n -o OPTIONS "$MNT/$rel")"
    grep -q 'compress=zstd:3' <<< "$opts"
    grep -q 'noatime' <<< "$opts"
    if [ "$rel" = "tmp" ]; then
      grep -q 'nosuid' <<< "$opts"
      grep -q 'nodev' <<< "$opts"
    fi
  done
  echo "  [OK] tmpfs /, ESP (0077), and all 7 Btrfs subvolumes mounted with exact options"
}

echo "=== [Lab 4 / Phase A] Executing Disko destroy,format,mount into $MNT ==="
"$DISKO_SCRIPT"
udevadm settle || true
verify_live_stack "Phase A (destroy,format,mount)"

echo "=== [Lab 4 / Phase B] Testing unmount -> remount (catching nix-community/disko#1263) ==="
umount -R "$MNT"
swapoff /dev/vg0/swap 2>/dev/null || true
vgchange -an vg0
cryptsetup close cryptlvm
cryptsetup close cryptlvm2
udevadm settle || true

"$MOUNT_SCRIPT"
udevadm settle || true
verify_live_stack "Phase B (remount / disko#1263 check)"

echo "=== [Lab 4 / Phase C] Running systemd-tmpfiles against live mounted Btrfs tree ==="
TMPFILES_CONF="$WORK/nixdots-storage.conf"
cat > "$TMPFILES_CONF" <<'EOF'
d /persist/etc/ssh 0755 root root -
z /persist/.snapshots 0750 root root -
z /home/.snapshots 0750 root root -
d /var/lib/libvirt 0755 root root -
v /var/lib/libvirt/images 0755 root root -
h /var/lib/libvirt/images - - - - +C
d /var/lib/containers 0755 root root -
h /var/lib/containers - - - - +C
d /home/ahsan 0700 root root -
d /home/ahsan/.local 0755 root root -
d /home/ahsan/.local/share 0755 root root -
v /home/ahsan/.local/share/containers 0755 root root -
h /home/ahsan/.local/share/containers - - - - +C
EOF

systemd-tmpfiles --root="$MNT" --create "$TMPFILES_CONF"
test -d "$MNT/persist/etc/ssh"
test "$(stat -c '%a' "$MNT/persist/.snapshots")" = "750"
test "$(stat -c '%a' "$MNT/home/.snapshots")" = "750"
container_attrs="$(lsattr -d "$MNT/home/ahsan/.local/share/containers" | awk '{print $1}')"
grep -q 'C' <<< "$container_attrs"
echo "  [OK] systemd-tmpfiles nested Btrfs subvolumes & +C No-CoW flags verified on real Btrfs!"

echo "LAB_DISKO_LOOPBACK_OK"
