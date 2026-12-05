#!/usr/bin/env bash
# Lab 7: systemd-resolved DNS-over-TLS behaviour lab (zero VM, zero root, zero host DNS touched).
# Renders the REAL resolved.conf of aevora (strict `DNSOverTLS=true`) and zephyrus (opportunistic),
# runs a real `systemd-resolved` inside `unshare --user --map-root-user --net --mount` against a
# local fixture that impersonates Quad9/Cloudflare (addresses on `lo`, throw-away CA + SNI certs).
# Needs a host systemd-resolved binary (Fedora/NixOS path auto-detected) and openssl + python3.
set -euo pipefail

REPO_ROOT="${NIXDOTS_REPO:-$(realpath "$(git rev-parse --show-toplevel 2>/dev/null || pwd)")}"
HERE="$REPO_ROOT/nix/labs"

if [ "${NIXDOTS_NETNS_INNER:-0}" != "1" ]; then
  echo "== Lab 7: systemd-resolved DNS-over-TLS (isolated netns) =="
  RESOLVED_BIN=""
  for c in "${RESOLVED_BIN_OVERRIDE:-}" /usr/lib/systemd/systemd-resolved /lib/systemd/systemd-resolved \
    /run/current-system/sw/lib/systemd/systemd-resolved; do
    if [ -n "$c" ] && [ -x "$c" ]; then RESOLVED_BIN="$c"; break; fi
  done
  if [ -z "$RESOLVED_BIN" ]; then
    echo "  SKIP  no systemd-resolved binary found (set RESOLVED_BIN_OVERRIDE)"
    exit 0
  fi
  WORK="$(mktemp -d)"
  trap 'rm -rf "$WORK"' EXIT
  echo "  rendering resolved.conf via nix eval (offline)..."
  NIXDOTS_REPO="$REPO_ROOT" nix eval --offline --no-write-lock-file --impure --json \
    --file "$HERE/render-rulesets.nix" >"$WORK/rendered.json"
  jq -r '.aevoraResolved' "$WORK/rendered.json" >"$WORK/aevora-resolved.conf"
  jq -r '.zephyrusResolved' "$WORK/rendered.json" >"$WORK/zephyrus-resolved.conf"
  export NIXDOTS_NETNS_INNER=1 RESOLVED_BIN
  exec unshare --user --map-root-user --map-auto --net --mount -- bash "$0" "$WORK"
fi

WORK="$1"
pass=0
fail=0
ok() { printf '  PASS  %s\n' "$1"; pass=$((pass + 1)); }
bad() { printf '  FAIL  %s\n' "$1"; fail=$((fail + 1)); }
expect() {
  if [ "$2" = "$3" ]; then
    ok "$1 ($3)"
  else
    bad "$1 (wanted $2, got $3)"
    if [ "${LAB_DEBUG:-0}" = 1 ]; then
      echo "---- resolved.log ----" >&2
      tail -40 "$WORK/resolved.log" >&2 || true
      echo "---- fixture.log ----" >&2
      tail -20 "$WORK/fixture.log" >&2 || true
    fi
  fi
}

FIXTURE_PID=""
RESOLVED_PID=""
stop_fixture() { [ -n "$FIXTURE_PID" ] && kill "$FIXTURE_PID" 2>/dev/null || true; FIXTURE_PID=""; sleep 0.2; }
stop_resolved() { [ -n "$RESOLVED_PID" ] && kill "$RESOLVED_PID" 2>/dev/null || true; RESOLVED_PID=""; sleep 0.3; }
cleanup() { stop_fixture; stop_resolved; }
trap cleanup EXIT

ip link set lo up
# resolved reports `network-down` unless a non-loopback link is up and routable: add a veth pair.
ip link add vfake0 type veth peer name vfake1
ip addr add 192.0.2.1/24 dev vfake0
ip link set vfake0 up
ip link set vfake1 up
ip route add default via 192.0.2.254 dev vfake0 onlink
# Fresh /run (tmpfs) so resolved's runtime state never touches the host.
mount -t tmpfs tmpfs /run
mkdir -p /run/systemd/resolved.conf.d
# resolved drops to its own (subuid-mapped) `systemd-resolve` account: the work dir must be traversable.
chmod 755 "$WORK"

SERVERS=(9.9.9.9 149.112.112.112 1.1.1.1 1.0.0.1)
SERVERS6=(2620:fe::fe 2620:fe::9 2606:4700:4700::1111 2606:4700:4700::1001)
HAVE_V6=1
for a in "${SERVERS[@]}"; do ip addr add "$a/32" dev lo; done
for a in "${SERVERS6[@]}"; do ip -6 addr add "$a/128" dev lo nodad 2>/dev/null || HAVE_V6=0; done
ALL=("${SERVERS[@]}")
[ "$HAVE_V6" = 1 ] && ALL+=("${SERVERS6[@]}")

# ---- throw-away PKI ---------------------------------------------------------------------------
openssl req -x509 -newkey rsa:2048 -nodes -keyout "$WORK/ca.key" -out "$WORK/ca.pem" -days 2 \
  -subj "/CN=nixdots-lab-ca" >/dev/null 2>&1
mkleaf() { # mkleaf <name> <san>
  openssl req -newkey rsa:2048 -nodes -keyout "$WORK/$1.key" -out "$WORK/$1.csr" -subj "/CN=$1" >/dev/null 2>&1
  printf 'subjectAltName=%s\nextendedKeyUsage=serverAuth\n' "$2" >"$WORK/$1.ext"
  openssl x509 -req -in "$WORK/$1.csr" -CA "$WORK/ca.pem" -CAkey "$WORK/ca.key" -CAcreateserial \
    -out "$WORK/$1.pem" -days 2 -extfile "$WORK/$1.ext" >/dev/null 2>&1
}
mkleaf good "DNS:dns.quad9.net,DNS:cloudflare-dns.com"
mkleaf evil "DNS:evil.example.invalid"
export SSL_CERT_FILE="$WORK/ca.pem" SSL_CERT_DIR="$WORK/none"
chmod 644 "$WORK"/*.pem

start_fixture() { # start_fixture <answer> <tls|plain|both> [cert]
  local answer="$1" mode="$2" cert="${3:-good}"
  local args=(--answer "$answer")
  case "$mode" in *plain* | both) args+=(--plain "${ALL[@]}") ;; esac
  case "$mode" in *tls* | both) args+=(--tls "${ALL[@]}" --cert "$WORK/$cert.pem" --key "$WORK/$cert.key") ;; esac
  python3 "$HERE/dns-fixture.py" "${args[@]}" >"$WORK/fixture.log" 2>&1 &
  FIXTURE_PID=$!
  sleep 0.6
}

start_resolved() { # start_resolved <conf>
  cp "$1" /run/systemd/resolved.conf.d/00-nixdots.conf
  SYSTEMD_LOG_LEVEL="${LAB_RESOLVED_LOG_LEVEL:-info}" "$RESOLVED_BIN" >"$WORK/resolved.log" 2>&1 &
  RESOLVED_PID=$!
  for _ in $(seq 1 40); do
    if dig +time=1 +tries=1 +short @127.0.0.53 localhost >/dev/null 2>&1; then return 0; fi
    kill -0 "$RESOLVED_PID" 2>/dev/null || break
    sleep 0.2
  done
  echo "ERROR: systemd-resolved did not come up; log:" >&2
  cat "$WORK/resolved.log" >&2
  return 1
}

q() { # q <name> -> first A answer, or NOANSWER (SERVFAIL / timeout = failed closed)
  local out
  out="$(dig +time=12 +tries=1 +noall +comments +answer @127.0.0.53 "$1" A 2>&1 || true)"
  if grep -q 'status: NOERROR' <<<"$out" && grep -qE '\sA\s' <<<"$out"; then
    awk '$4=="A"{print $5; exit}' <<<"$out"
  else
    echo NOANSWER
  fi
}

# conf sanity from the real rendered configs
conf_has() { # conf_has <desc> <file> <pattern>
  if grep -q -- "$3" "$2"; then ok "$1"; else bad "$1"; fi
}
conf_has "aevora conf: DNSOverTLS=true" "$WORK/aevora-resolved.conf" '^DNSOverTLS=true'
conf_has "aevora conf: DNSSEC=false (upstream DoT validates)" "$WORK/aevora-resolved.conf" '^DNSSEC=false'
conf_has "zephyrus conf: DNSOverTLS=opportunistic" "$WORK/zephyrus-resolved.conf" '^DNSOverTLS=opportunistic'
conf_has "aevora conf: SNI hostnames present" "$WORK/aevora-resolved.conf" 'dns.quad9.net'

echo "-- strict (aevora): DoT fixture up, good certificate"
start_fixture 192.0.2.10 tls good
start_resolved "$WORK/aevora-resolved.conf" || { bad "resolved start (aevora)"; echo "== Lab 7 result: ${pass} passed, 1 failed =="; exit 1; }
expect "strict resolves over DoT" 192.0.2.10 "$(q strict1.test)"

echo "-- vpn-dns-fanout dispatcher drop-in + SIGHUP reload"
DISPATCHER="$REPO_ROOT/modules/system/network/vpn-dns-fanout-dispatcher.sh"
DROPIN="/run/systemd/resolved.conf.d/90-vpn-no-global-routing.conf"
RESOLVED_DROPIN_DIR=/run/systemd/resolved.conf.d bash "$DISPATCHER" eth0 up
if [ ! -e "$DROPIN" ]; then ok "dispatcher ignores non-VPN link up"; else bad "dispatcher created drop-in for eth0"; fi
RESOLVED_DROPIN_DIR=/run/systemd/resolved.conf.d bash "$DISPATCHER" wgpia0 up
if [ -f "$DROPIN" ] && grep -qx 'Domains=' "$DROPIN" && [ "$(stat -c %a "$DROPIN")" = 644 ]; then
  ok "dispatcher writes 0644 Domains= reset drop-in on wgpia0 up"
else
  bad "dispatcher failed to write valid drop-in on wgpia0 up"
fi
kill -HUP "$RESOLVED_PID"
sleep 0.4
if kill -0 "$RESOLVED_PID" 2>/dev/null && ! grep -qiE 'failed to parse|unknown key name' "$WORK/resolved.log"; then
  ok "systemd-resolved reloads Domains= drop-in via SIGHUP cleanly"
else
  bad "systemd-resolved failed SIGHUP reload with Domains= drop-in"
fi
RESOLVED_DROPIN_DIR=/run/systemd/resolved.conf.d bash "$DISPATCHER" wgpia0 down
if [ ! -e "$DROPIN" ]; then ok "dispatcher removes drop-in on wgpia0 down"; else bad "dispatcher left stale drop-in on wgpia0 down"; fi
kill -HUP "$RESOLVED_PID"
sleep 0.4
expect "strict resolves over DoT again after drop-in removed + SIGHUP" 192.0.2.10 "$(q strict-after-vpn.test)"
VPN_IP_IFACE=tun0 RESOLVED_DROPIN_DIR=/run/systemd/resolved.conf.d bash "$DISPATCHER" eth0 vpn-up
if [ -f "$DROPIN" ]; then ok "dispatcher writes drop-in on OpenVPN vpn-up (tun0)"; else bad "dispatcher missed OpenVPN vpn-up"; fi
VPN_IP_IFACE=tun0 RESOLVED_DROPIN_DIR=/run/systemd/resolved.conf.d bash "$DISPATCHER" eth0 vpn-down
if [ ! -e "$DROPIN" ]; then ok "dispatcher removes drop-in on OpenVPN vpn-down (tun0)"; else bad "dispatcher left drop-in on vpn-down"; fi
stop_resolved
stop_fixture

echo "-- strict (aevora): only plaintext DNS reachable -> must fail closed"
start_fixture 192.0.2.66 plain
start_resolved "$WORK/aevora-resolved.conf"
expect "strict never falls back to plaintext"  NOANSWER "$(q strict2.test)"
stop_resolved
stop_fixture

echo "-- strict (aevora): DoT server presents a certificate for the wrong name"
start_fixture 192.0.2.10 tls evil
start_resolved "$WORK/aevora-resolved.conf"
expect "strict rejects wrong-SNI certificate"  NOANSWER "$(q strict3.test)"
stop_resolved
stop_fixture

echo "-- opportunistic (zephyrus): only plaintext DNS reachable -> falls back"
start_fixture 192.0.2.66 plain
start_resolved "$WORK/zephyrus-resolved.conf"
expect "opportunistic falls back to plaintext" 192.0.2.66 "$(q opp1.test)"
stop_resolved
stop_fixture

echo "-- opportunistic (zephyrus): DoT fixture up -> uses DoT"
start_fixture 192.0.2.10 tls good
start_resolved "$WORK/zephyrus-resolved.conf"
expect "opportunistic prefers DoT when available" 192.0.2.10 "$(q opp2.test)"
stop_resolved
stop_fixture

echo "== Lab 7 result: ${pass} passed, ${fail} failed =="
[ "$fail" -eq 0 ]
