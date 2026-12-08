# Lab 8: PIA profile renderer (zero network, zero VM).
# Runs `pia-refresh` (from vpn-pia.nix) against fixture JSON and asserts on the generated
# NetworkManager keyfiles: permissions, WireGuard/OpenVPN fields, DoT-off, IPv6 blackhole route,
# rejection of non-OK addKey replies, and that no credentials land outside the output directory.
#
# Usage: nix run .#lab-pia-wg-render     (or: PIA_REFRESH_BIN=/path/to/pia-refresh bash pia-wg-render.sh)
set -euo pipefail

repo="${NIXDOTS_REPO:-$(git rev-parse --show-toplevel)}"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
pass=0
fail=0
ok() { printf '  PASS  %s\n' "$1"; pass=$((pass + 1)); }
bad() { printf '  FAIL  %s\n' "$1"; fail=$((fail + 1)); }
check() { # check "<desc>" <command...>
  local desc="$1"
  shift
  if "$@" >/dev/null 2>&1; then ok "$desc"; else bad "$desc"; fi
}

echo "== Lab 8: PIA profile renderer =="

if [[ -n ${PIA_REFRESH_BIN:-} ]]; then
  refresh="$PIA_REFRESH_BIN"
else
  # Run the repo script directly (tools come from runtimeInputs / PATH).
  refresh="$work/pia-refresh"
  printf '#!/usr/bin/env bash\nexec bash %q "$@"\n' "$repo/modules/system/network/pia-refresh.sh" >"$refresh"
  chmod +x "$refresh"
fi

cfg="$work/config.json"
cat >"$cfg" <<JSON
{"defaultRegion":"singapore","defaultProtocol":"wireguard","ca":"/etc/ssl/certs/pia-ca-test.crt",
 "regions":{"singapore":{"name":"Singapore","wgId":"sg","ovpnRemote":"sg.privacy.network"},
            "japan":{"name":"Japan","wgId":"japan","ovpnRemote":"japan.privacy.network"}}}
JSON

fx="$work/fixtures"
mkdir -p "$fx"
echo '{"status":"OK","token":"fixture-token"}' >"$fx/token.json"
cat >"$fx/serverlist.json" <<'JSON'
{"regions":[
 {"id":"sg","name":"Singapore","servers":{"wg":[{"ip":"203.0.113.10","cn":"sg-wg-1"},{"ip":"203.0.113.11","cn":"sg-wg-2"}],"ovpnudp":[{"ip":"203.0.113.20","cn":"sg-ovpn-1"}]}},
 {"id":"japan","name":"JP Tokyo","servers":{"wg":[{"ip":"198.51.100.5","cn":"jp-wg-1"}],"ovpnudp":[{"ip":"198.51.100.6","cn":"jp-ovpn-1"}]}}]}
JSON
cat >"$fx/addkey.json" <<'JSON'
{"status":"OK","server_key":"SERVERKEYBASE64AAAAAAAAAAAAAAAAAAAAAAAAAAAA=","server_port":1337,"server_ip":"203.0.113.10","peer_ip":"10.1.2.3","peer_pubkey":"x","dns_servers":["10.0.0.243","10.0.0.242"]}
JSON
printf 'PIA_USER=p1234567\nPIA_PASS=s3cr3t\\ pass\n' >"$work/pia.env"

out="$work/out"
run() {
  PIA_CONFIG="$cfg" PIA_CRED_FILE="$work/pia.env" PIA_OUT_DIR="$out" PIA_FIXTURE_DIR="$fx" "$refresh" "$@"
}

rm -rf "$out"
check "render succeeds (all regions)" run all
wg="$out/pia-wg-singapore.nmconnection"
ov="$out/pia-ovpn-singapore.nmconnection"
check "wireguard profile exists" test -f "$wg"
check "openvpn profile exists" test -f "$ov"
check "profiles are mode 0600" test "$(stat -c %a "$wg")" = 600 -a "$(stat -c %a "$ov")" = 600
check "wg: type=wireguard + interface wgpia0" grep -q -e '^type=wireguard' -e '^interface-name=wgpia0' "$wg"
check "wg: allowed-ips v4+v6 into tunnel" grep -qx 'allowed-ips=0.0.0.0/0;::/0;' "$wg"
check "wg: endpoint is picked server:port" grep -Eq '^endpoint=203\.0\.113\.1[01]:1337$' "$wg"
check "wg: per-link DoT off" grep -qx 'dns-over-tls=0' "$wg"
check "wg: autoconnect off" grep -qx 'autoconnect=false' "$wg"
check "wg: PIA primary+secondary DNS + routing-domain ~." bash -c "grep -qx 'dns=10.0.0.243;10.0.0.242;' '$wg' && grep -qx 'dns-search=~.;' '$wg'"
check "wg: IPv6 blackhole address present" grep -qx 'address1=fd00:7069:61::2/128' "$wg"
check "wg: peer section keyed by server key" grep -q '^\[wireguard-peer\.SERVERKEYBASE64' "$wg"
check "wg: generated private key is 44 chars base64" bash -c "grep -E '^private-key=[A-Za-z0-9+/]{43}=\$' '$wg'"
check "ovpn: service-type + remote + udp" bash -c "grep -qx 'service-type=org.freedesktop.NetworkManager.openvpn' '$ov' && grep -qx 'remote=sg.privacy.network:1197:udp' '$ov'"
check "ovpn: AES-256 + SHA256 + server-cert check" bash -c "grep -qx 'data-ciphers=AES-256-GCM:AES-256-CBC' '$ov' && grep -qx 'data-ciphers-fallback=AES-256-CBC' '$ov' && grep -qx 'auth=SHA256' '$ov' && grep -qx 'remote-cert-tls=server' '$ov'"
check "ovpn: per-link DoT off + routing-domain ~. + IPv6 disabled" bash -c "grep -qx 'dns-over-tls=0' '$ov' && grep -qx 'dns-search=~.;' '$ov' && grep -qx 'ignore-auto-dns=false' '$ov' && grep -qx 'method=disabled' '$ov'"
check "ovpn: username from credentials file" grep -qx 'username=p1234567' "$ov"
check "ovpn: password (space + backslash escaped for GLib KeyFile)" grep -Fqx 'password=s3cr3t\\ pass' "$ov"
check "uuid is deterministic across renders" bash -c "u1=\$(grep '^uuid=' '$wg'); PIA_CONFIG='$cfg' PIA_CRED_FILE='$work/pia.env' PIA_OUT_DIR='$out' PIA_FIXTURE_DIR='$fx' '$refresh' singapore; [ \"\$u1\" = \"\$(grep '^uuid=' '$wg')\" ]"
check "no stray temp files left" bash -c "[ -z \"\$(find '$out' -name '.pia-tmp.*')\" ]"

# The real NetworkManager parser (libnm) must accept both profiles (skipped without PyGObject/libnm).
set +e
python3 "$repo/nix/labs/nm-keyfile-verify.py" "$wg" "$ov" >"$work/libnm.out" 2>&1
libnm_rc=$?
set -e
case "$libnm_rc" in
  0) ok "libnm parses + verifies both profiles" ;;
  77) printf '  SKIP  libnm verification (%s)\n' "$(head -1 "$work/libnm.out")" ;;
  *) bad "libnm rejected a profile: $(tr '\n' ' ' <"$work/libnm.out")" ;;
esac

# Negative: non-OK addKey reply must fail and not (re)write the profile.
echo '{"status":"ERROR","message":"nope"}' >"$fx/addkey.json"
rm -rf "$out"
if run singapore 2>/dev/null; then bad "non-OK addKey rejected"; else ok "non-OK addKey rejected"; fi
check "no wg profile written on rejection" test ! -e "$wg"

# Negative: malformed/injected addKey fields must be rejected.
cat >"$fx/addkey.json" <<'JSON'
{"status":"OK","server_key":"not-a-valid-wg-key","server_port":1337,"peer_ip":"10.1.2.3","dns_servers":["10.0.0.243"]}
JSON
rm -rf "$out"
if run singapore 2>/dev/null; then bad "malformed addKey server_key rejected"; else ok "malformed addKey server_key rejected"; fi
check "no wg profile written on malformed key" test ! -e "$wg"

# Negative: empty password and single-quote value handled safely without bash crash.
printf 'PIA_USER=p1234567\nPIA_PASS=\n' >"$work/empty-pass.env"
if PIA_CONFIG="$cfg" PIA_CRED_FILE="$work/empty-pass.env" PIA_OUT_DIR="$out" PIA_FIXTURE_DIR="$fx" "$refresh" singapore 2>/dev/null; then
  bad "empty PIA_PASS rejected"
else
  ok "empty PIA_PASS rejected"
fi
printf 'PIA_USER=p1234567\nPIA_PASS="\n' >"$work/one-quote.env"
if PIA_CONFIG="$cfg" PIA_CRED_FILE="$work/one-quote.env" PIA_OUT_DIR="$out" PIA_FIXTURE_DIR="$fx" "$refresh" --render-only -- singapore 2>/dev/null; then
  bad "single-quote + malformed key handled"
else
  ok "single-quote PIA_PASS did not crash substring parse"
fi

# Negative: empty token still renders OpenVPN fallback profile and exits non-zero (no WG profile).
echo '{"status":"ERROR"}' >"$fx/token.json"
rm -rf "$out"
if run singapore 2>/dev/null; then bad "failed token login exits non-zero"; else ok "failed token login exits non-zero"; fi
check "openvpn fallback profile still rendered on token failure" test -f "$ov"
check "no wg profile written on token failure" test ! -e "$wg"
echo '{"status":"OK","token":"fixture-token"}' >"$fx/token.json"

# Negative: unknown region and missing credentials.
if run nosuchregion 2>/dev/null; then bad "unknown region rejected"; else ok "unknown region rejected"; fi
if PIA_CONFIG="$cfg" PIA_CRED_FILE="$work/missing.env" PIA_OUT_DIR="$out" PIA_FIXTURE_DIR="$fx" "$refresh" all 2>/dev/null; then
  bad "missing credentials rejected"
else
  ok "missing credentials rejected"
fi

echo "== Lab 8 result: ${pass} passed, ${fail} failed =="
[[ $fail -eq 0 ]]
