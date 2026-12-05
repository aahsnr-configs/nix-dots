#!/usr/bin/env bash
# Lab 6: nftables firewall behavioural lab (zero VM, zero root, zero host rules touched).
# Renders the REAL rulesets of aevora/zephyrus (modules/system/network/firewall.nix + openssh + qemu
# + podman + vpn-pia killswitch), loads them into a private `unshare --user --map-root-user --net`
# "host" namespace, wires veth peers (LAN, WAN, libvirt `virbr0`, `podman0`, VPN `proton0`) and
# asserts who can reach what. Peers are anonymous namespaces driven with nsenter.
#
# nft `log` statements do not emit in a non-init netns (exercised here for syntax only);
# the killswitch table loads verbatim because `meta skgid` needs no cgroupv2 path at load time.
set -euo pipefail

REPO_ROOT="${NIXDOTS_REPO:-$(realpath "$(git rev-parse --show-toplevel 2>/dev/null || pwd)")}"

if [ "${NIXDOTS_NETNS_INNER:-0}" != "1" ]; then
  echo "== Lab 6: nftables firewall behaviour (isolated netns) =="
  WORK="$(mktemp -d)"
  trap 'rm -rf "$WORK"' EXIT
  echo "  rendering rulesets via nix eval (offline)..."
  NIXDOTS_REPO="$REPO_ROOT" nix eval --offline --no-write-lock-file --impure --json \
    --file "$REPO_ROOT/nix/labs/render-rulesets.nix" >"$WORK/rendered.json"
  jq -r '.aevora' "$WORK/rendered.json" >"$WORK/aevora.nft"
  jq -r '.zephyrus' "$WORK/rendered.json" >"$WORK/zephyrus.nft"
  # Load the killswitch ruleset verbatim (no cgroupv2 path stripping needed).
  jq -r '.aevoraKillswitch' "$WORK/rendered.json" >"$WORK/killswitch.nft"
  export NIXDOTS_NETNS_INNER=1
  exec unshare --user --map-root-user --net -- bash "$0" "$WORK"
fi

WORK="$1"
declare -A PID
pass=0
fail=0
skip=0
ok() { printf '  PASS  %s\n' "$1"; pass=$((pass + 1)); }
bad() { printf '  FAIL  %s\n' "$1"; fail=$((fail + 1)); }
note() { printf '  SKIP  %s\n' "$1"; skip=$((skip + 1)); }
expect() { # expect "<desc>" <wanted> <got>
  if [ "$2" = "$3" ]; then ok "$1 ($3)"; else bad "$1 (wanted $2, got $3)"; fi
}

cleanup() {
  for p in "${PID[@]:-}"; do
    [ -n "$p" ] && kill "$p" 2>/dev/null || true
  done
  jobs -p | xargs -r kill 2>/dev/null || true
}
trap cleanup EXIT

cat >"$WORK/probe.py" <<'PY'
import socket, sys
kind, addr, port, timeout = sys.argv[1], sys.argv[2], int(sys.argv[3]), float(sys.argv[4])
src = sys.argv[5] if len(sys.argv) > 5 else None
fam = socket.AF_INET6 if ":" in addr else socket.AF_INET
typ = socket.SOCK_STREAM if kind == "tcp" else socket.SOCK_DGRAM
s = socket.socket(fam, typ)
s.settimeout(timeout)
try:
    if src:
        s.bind((src, 0))
    s.connect((addr, port))
    if kind == "tcp":
        print("open")
    else:
        s.send(b"q")
        s.recv(64)
        print("reply")
except socket.timeout:
    print("timeout")
except ConnectionRefusedError:
    print("refused")
except OSError:
    print("unreach")
PY

cat >"$WORK/serve.py" <<'PY'
import select, socket, sys, threading
specs = sys.argv[1:]
def tcp(port):
    s = socket.socket(socket.AF_INET6, socket.SOCK_STREAM)
    s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    s.setsockopt(socket.IPPROTO_IPV6, socket.IPV6_V6ONLY, 0)
    s.bind(("::", port)); s.listen(64)
    while True:
        c, _ = s.accept(); c.close()
def udp(port):
    s = socket.socket(socket.AF_INET6, socket.SOCK_DGRAM)
    s.setsockopt(socket.IPPROTO_IPV6, socket.IPV6_V6ONLY, 0)
    s.bind(("::", port))
    while True:
        d, a = s.recvfrom(64); s.sendto(b"r", a)
for sp in specs:
    k, p = sp.split(":")
    threading.Thread(target=tcp if k == "tcp" else udp, args=(int(p),), daemon=True).start()
threading.Event().wait()
PY

# pe <peer> <cmd...>: run a command inside a peer namespace.
pe() { local n="$1"; shift; nsenter -t "${PID[$n]}" -n -- "$@"; }
# probe <peer|host> <tcp|udp> <addr> <port> [timeout] [src]
probe() {
  local who="$1" kind="$2" addr="$3" port="$4" t="${5:-0.7}" src="${6:-}"
  if [ "$who" = host ]; then
    python3 "$WORK/probe.py" "$kind" "$addr" "$port" "$t" ${src:+"$src"}
  else
    pe "$who" python3 "$WORK/probe.py" "$kind" "$addr" "$port" "$t" ${src:+"$src"}
  fi
}
serve() { # serve <peer|host> <specs...>
  local who="$1"; shift
  if [ "$who" = host ]; then
    python3 "$WORK/serve.py" "$@" >/dev/null 2>&1 &
  else
    nsenter -t "${PID[$who]}" -n -- python3 "$WORK/serve.py" "$@" >/dev/null 2>&1 &
  fi
}
mkpeer() { # mkpeer <name> <host-if> <host-v4/len> <peer-v4/len> [host-v6/len peer-v6/len]
  local name="$1" hif="$2" hv4="$3" pv4="$4" hv6="${5:-}" pv6="${6:-}" me
  me="$(readlink /proc/self/ns/net)"
  unshare --net -- sleep 3600 &
  PID[$name]=$!
  for _ in $(seq 1 50); do
    [ "$(readlink "/proc/${PID[$name]}/ns/net" 2>/dev/null)" != "$me" ] && break
    sleep 0.05
  done
  ip link add "$hif" type veth peer name eth0 netns "${PID[$name]}"
  ip addr add "$hv4" dev "$hif"
  ip link set "$hif" up
  pe "$name" ip link set lo up
  pe "$name" ip addr add "$pv4" dev eth0
  pe "$name" ip link set eth0 up
  if [ -n "$hv6" ] && [ "$HAVE_V6" = 1 ]; then
    ip -6 addr add "$hv6" dev "$hif" nodad
    pe "$name" ip -6 addr add "$pv6" dev eth0 nodad
  fi
}
load() { # load <ruleset.nft>
  nft flush ruleset
  if ! nft -f "$1" 2>"$WORK/nft.err"; then
    echo "ERROR: failed to load $1:" >&2
    cat "$WORK/nft.err" >&2
    exit 1
  fi
}

ip link set lo up
echo 0 >/proc/sys/net/ipv4/ip_unprivileged_port_start 2>/dev/null || true
echo 1 >/proc/sys/net/ipv4/ip_forward
HAVE_V6=1
ip -6 addr add fd00:dead::1/64 dev lo nodad 2>/dev/null || HAVE_V6=0
[ "$HAVE_V6" = 1 ] && ip -6 addr del fd00:dead::1/64 dev lo 2>/dev/null || true
[ "$HAVE_V6" = 1 ] && echo 1 >/proc/sys/net/ipv6/conf/all/forwarding || true

# ---- topology -------------------------------------------------------------------------------
mkpeer lan lan0 192.168.1.10/24 192.168.1.2/24 fd00::10/64 fd00::2/64
pe lan ip addr add 192.168.1.3/24 dev eth0
mkpeer wan wan0 203.0.113.10/24 203.0.113.2/24 2001:db8::10/64 2001:db8::2/64
mkpeer vm virbr0 192.168.122.1/24 192.168.122.2/24
mkpeer ctr podman0 10.88.0.1/16 10.88.0.2/16
mkpeer vpn proton0 10.2.0.2/24 10.2.0.1/24
# Give WAN peer one pinned Quad9 DoT IP (9.9.9.9) and a route to PIA's internal DNS IP (10.0.0.243)
# so the lab verifies DoT pinning and off-tunnel PIA DNS leak blocking.
pe wan ip addr add 9.9.9.9/32 dev eth0
pe wan ip addr add 10.0.0.243/32 dev eth0
ip route add 9.9.9.9/32 via 203.0.113.2 dev wan0
ip route add 10.0.0.243/32 via 203.0.113.2 dev wan0
# default routes + return routes (the lab tests the filter, not NAT)
pe vm ip route add default via 192.168.122.1
pe ctr ip route add default via 10.88.0.1
pe lan ip route add default via 192.168.1.10
for r in 192.168.122.0/24 10.88.0.0/16 192.168.1.0/24; do pe wan ip route add "$r" via 203.0.113.10; done

serve host tcp:47 tcp:53 udp:53 udp:5353
serve wan tcp:853 udp:853 tcp:80 tcp:443 udp:53 udp:1337 tcp:1337
serve vpn udp:53 tcp:80
serve vm tcp:80
serve ctr tcp:80
sleep 0.6
echo "  topology up (IPv6: $HAVE_V6)"

ruleset_checks_common() {
  expect "LAN -> ssh tcp/47 accepted" open "$(probe lan tcp 192.168.1.10 47)"
  expect "WAN -> ssh tcp/47 silently dropped" timeout "$(probe wan tcp 203.0.113.10 47)"
  expect "WAN -> closed port stealth-dropped" timeout "$(probe wan tcp 203.0.113.10 9999)"
  expect "virbr0 guest -> ssh tcp/47 dropped" timeout "$(probe vm tcp 192.168.122.1 47)"
  expect "podman0 container -> ssh tcp/47 dropped" timeout "$(probe ctr tcp 10.88.0.1 47)"
  expect "commercial VPN peer (proton0) -> ssh tcp/47 dropped" timeout "$(probe vpn tcp 10.2.0.2 47)"
  expect "LAN -> mDNS udp/5353 accepted" reply "$(probe lan udp 192.168.1.10 5353)"
  expect "WAN -> mDNS udp/5353 dropped" timeout "$(probe wan udp 203.0.113.10 5353)"
  expect "virbr0 guest -> mDNS udp/5353 dropped" timeout "$(probe vm udp 192.168.122.1 5353)"
  expect "podman0 container -> mDNS udp/5353 dropped" timeout "$(probe ctr udp 10.88.0.1 5353)"
  expect "commercial VPN peer (proton0) -> mDNS udp/5353 dropped" timeout "$(probe vpn udp 10.2.0.2 5353)"
  expect "virbr0 guest -> DNS udp/53 accepted" reply "$(probe vm udp 192.168.122.1 53)"
  expect "virbr0 guest -> DNS tcp/53 accepted" open "$(probe vm tcp 192.168.122.1 53)"
  expect "virbr0 guest -> WAN forwarded" open "$(probe vm tcp 203.0.113.2 80)"
  expect "podman0 container -> WAN forwarded" open "$(probe ctr tcp 203.0.113.2 80)"
  expect "inter-bridge: virbr0 guest -> podman0 container dropped" timeout "$(probe vm tcp 10.88.0.2 80)"
  expect "inter-bridge: podman0 container -> virbr0 guest dropped" timeout "$(probe ctr tcp 192.168.122.2 80)"
  expect "LAN -> WAN forward dropped" timeout "$(probe lan tcp 203.0.113.2 80)"
  expect "WAN -> LAN forward dropped" timeout "$(probe wan tcp 192.168.1.2 80)"
  if [ "$HAVE_V6" = 1 ]; then
    expect "LAN (ULA fd00::/7) -> ssh over IPv6 accepted" open "$(probe lan tcp fd00::10 47)"
    expect "WAN (GUA) -> ssh over IPv6 dropped" timeout "$(probe wan tcp 2001:db8::10 47)"
  else
    note "IPv6 checks (no IPv6 in this sandbox)"
  fi
  if command -v ping >/dev/null 2>&1; then
    if pe wan ping -c1 -W1 203.0.113.10 >/dev/null 2>&1; then bad "ICMP echo from WAN answered"; else ok "ICMP echo from WAN not answered"; fi
  else
    note "ping not installed"
  fi
}

# ---- aevora (strict DoT + egress guard) -----------------------------------------------------
echo "-- aevora ruleset"
load "$WORK/aevora.nft"
ruleset_checks_common
expect "egress: host -> WAN udp/53 rejected" unreach "$(probe host udp 203.0.113.2 53)"
expect "egress: host -> WAN tcp/53 rejected (TCP reset)" refused "$(probe host tcp 203.0.113.2 53)"
expect "egress: host -> LAN udp/53 rejected" unreach "$(probe host udp 192.168.1.2 53)"
expect "egress: virbr0 guest -> WAN udp/53 blocked (forward)" unreach "$(probe vm udp 203.0.113.2 53)"
expect "egress: virbr0 guest -> WAN tcp/53 blocked (forward)" refused "$(probe vm tcp 203.0.113.2 53)"
expect "egress: podman0 container -> WAN udp/53 blocked (forward)" unreach "$(probe ctr udp 203.0.113.2 53)"
expect "egress: loopback stub 127.0.0.1:53 allowed" reply "$(probe host udp 127.0.0.1 53)"
expect "egress: VPN iface (proton0) udp/53 allowed" reply "$(probe host udp 10.2.0.1 53)"
expect "input: virbr0 guest -> host tcp/53 still allowed" open "$(probe vm tcp 192.168.122.1 53)"
expect "egress: pinned DoT (9.9.9.9:853/tcp) allowed" open "$(probe host tcp 9.9.9.9 853)"
expect "egress: unpinned DoT (203.0.113.2:853/tcp) rejected (TCP reset)" refused "$(probe host tcp 203.0.113.2 853)"
expect "egress: off-tunnel DoQ (9.9.9.9:853/udp) rejected" unreach "$(probe host udp 9.9.9.9 853)"
expect "egress: virbr0 guest -> unpinned DoT (203.0.113.2:853/tcp) blocked (forward)" refused "$(probe vm tcp 203.0.113.2 853)"
expect "egress: virbr0 guest -> DoQ (9.9.9.9:853/udp) blocked (forward)" unreach "$(probe vm udp 9.9.9.9 853)"
expect "egress: ordinary https unaffected" open "$(probe host tcp 203.0.113.2 443)"

echo "-- aevora SSH rate limit (new LAN source 192.168.1.3)"
opens=0
timeouts=0
for _ in $(seq 1 14); do
  r="$(probe lan tcp 192.168.1.10 47 0.4 192.168.1.3)"
  case "$r" in open) opens=$((opens + 1)) ;; timeout) timeouts=$((timeouts + 1)) ;; esac
done
if [ "$opens" -ge 4 ] && [ "$opens" -le 9 ] && [ "$timeouts" -ge 1 ]; then
  ok "rate limit enforced (opens=$opens, dropped=$timeouts of 14)"
else
  bad "rate limit (opens=$opens, dropped=$timeouts of 14; wanted 4..9 opens and >=1 dropped)"
fi
if grep -q '192.168.1.3' <<<"$(nft list set inet nixos-fw ssh_ratelimit_v4 2>/dev/null)"; then
  ok "ssh_ratelimit_v4 set tracks the offending source"
else
  bad "ssh_ratelimit_v4 set does not contain 192.168.1.3"
fi
expect "other LAN source unaffected by the limit" open "$(probe lan tcp 192.168.1.10 47 0.7 192.168.1.2)"

# ---- zephyrus (opportunistic DoT, no egress guard) -------------------------------------------
echo "-- zephyrus ruleset"
load "$WORK/zephyrus.nft"
ruleset_checks_common
expect "no egress guard: host -> WAN udp/53 allowed" reply "$(probe host udp 203.0.113.2 53 1.0)"

# ---- aevora + PIA killswitch -----------------------------------------------------------------
echo "-- aevora + PIA killswitch"
load "$WORK/killswitch.nft"
expect "killswitch: off-tunnel https rejected (TCP reset)" refused "$(probe host tcp 203.0.113.2 443)"
expect "killswitch: off-tunnel IPv4 http rejected (TCP reset)" refused "$(probe host tcp 203.0.113.2 80)"
expect "killswitch: off-tunnel UDP rejected" unreach "$(probe host udp 203.0.113.2 443)"
expect "killswitch: tunnel (proton0) traffic allowed" open "$(probe host tcp 10.2.0.1 80)"
expect "killswitch: LAN traffic allowed" refused "$(probe host tcp 192.168.1.2 80)"
expect "killswitch: unpopulated PIA udp/1337 rejected" unreach "$(probe host udp 203.0.113.2 1337)"
nft add element inet nixdots-vpn-killswitch pia_endpoints_v4 '{ 203.0.113.2 }'
expect "killswitch: allowlisted PIA WireGuard udp/1337 allowed" reply "$(probe host udp 203.0.113.2 1337)"
expect "killswitch: non-allowlisted WAN udp/1337 (9.9.9.9) rejected" unreach "$(probe host udp 9.9.9.9 1337)"
expect "killswitch: pinned DoT (9.9.9.9:853) allowed" open "$(probe host tcp 9.9.9.9 853)"
expect "killswitch: unpinned DoT (203.0.113.2:853) rejected" refused "$(probe host tcp 203.0.113.2 853)"
expect "killswitch: PIA internal DNS off-tunnel (10.0.0.243) rejected" unreach "$(probe host udp 10.0.0.243 53)"
expect "killswitch: virbr0 guest -> WAN tcp/80 dropped (forward)" timeout "$(probe vm tcp 203.0.113.2 80)"
expect "killswitch: podman0 container -> WAN tcp/80 dropped (forward)" timeout "$(probe ctr tcp 203.0.113.2 80)"
if [ "$HAVE_V6" = 1 ]; then
  expect "killswitch: off-tunnel IPv6 GUA rejected (TCP reset)" refused "$(probe host tcp 2001:db8::2 443)"
fi
expect "killswitch: loopback allowed" reply "$(probe host udp 127.0.0.1 53)"

echo "== Lab 6 result: ${pass} passed, ${fail} failed, ${skip} skipped =="
[ "$fail" -eq 0 ]
