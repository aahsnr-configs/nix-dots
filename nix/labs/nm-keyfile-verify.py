#!/usr/bin/env python3
"""Validate rendered PIA keyfiles with libnm itself (the real NetworkManager parser/verifier).

Usage: nm-keyfile-verify.py <file.nmconnection>...
Exits 77 (skip) when PyGObject/libnm is unavailable, 1 on any invalid profile.
"""
import os
import sys

try:
    import gi

    gi.require_version("NM", "1.0")
    from gi.repository import GLib, NM
except Exception as exc:  # pragma: no cover - environment dependent
    print(f"SKIP: libnm via PyGObject unavailable ({exc})")
    sys.exit(77)

rc = 0
for path in sys.argv[1:]:
    kf = GLib.KeyFile()
    kf.load_from_file(path, GLib.KeyFileFlags.NONE)
    try:
        conn = NM.keyfile_read(kf, os.path.dirname(path), NM.KeyfileHandlerFlags.NONE, None, None)
        conn.verify()
        conn.normalize()
    except Exception as exc:
        print(f"INVALID {os.path.basename(path)}: {exc}")
        rc = 1
        continue
    s_con = conn.get_setting_connection()
    kind = conn.get_connection_type()
    extra = ""
    if kind == "wireguard":
        wg = conn.get_setting_by_name(NM.SETTING_WIREGUARD_SETTING_NAME)
        peer = wg.get_peer(0)
        if peer is None:
            print(f"INVALID {os.path.basename(path)}: libnm dropped the WireGuard peer (bad key?)")
            rc = 1
            continue
        extra = (
            f" peers={wg.get_peers_len()} endpoint={peer.get_endpoint()}"
            f" allowed_ips={[peer.get_allowed_ip(i, None) for i in range(peer.get_allowed_ips_len())]}"
            f" keepalive={peer.get_persistent_keepalive()}"
        )
    elif kind == "vpn":
        vpn = conn.get_setting_vpn()
        extra = f" service={vpn.get_service_type()} remote={vpn.get_data_item('remote')}"
    dot = s_con.get_dns_over_tls()
    print(f"VALID {os.path.basename(path)}: type={kind} dns-over-tls={int(dot)}{extra}")
    if int(dot) != 0:
        print("  ERROR: dns-over-tls must be 0 (off) for PIA profiles")
        rc = 1
sys.exit(rc)
