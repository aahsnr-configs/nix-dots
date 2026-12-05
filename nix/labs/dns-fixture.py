#!/usr/bin/env python3
"""Tiny DNS fixture for Lab 7: plaintext (udp+tcp/53) and DNS-over-TLS (tcp/853) responder.

Answers every A query with --answer, AAAA/other types with an empty NOERROR.
Usage: dns-fixture.py --answer IP [--plain ADDR...] [--tls ADDR... --cert F --key F]
"""
import argparse
import socket
import ssl
import struct
import threading


def build_reply(query: bytes, answer_ip: str) -> bytes:
    qid = query[:2]
    # Walk the question name.
    i = 12
    while query[i] != 0:
        i += query[i] + 1
    qend = i + 5  # root label + qtype(2) + qclass(2)
    qtype = struct.unpack("!H", query[i + 1 : i + 3])[0]
    question = query[12:qend]
    is_a = qtype == 1
    flags = 0x8180  # QR RD RA
    arcount = struct.unpack("!H", query[10:12])[0]
    # Echo an EDNS0 OPT record when the query carries one: resolved otherwise downgrades the
    # server's feature level (and in opportunistic mode drops DoT) as "not EDNS0-capable".
    has_opt = arcount >= 1 and len(query) >= qend + 11 and query[qend] == 0 and query[qend + 1 : qend + 3] == b"\x00\x29"
    header = qid + struct.pack("!HHHHH", flags, 1, 1 if is_a else 0, 0, 1 if has_opt else 0)
    reply = header + question
    if is_a:
        reply += b"\xc0\x0c" + struct.pack("!HHIH", 1, 1, 30, 4) + socket.inet_aton(answer_ip)
    if has_opt:
        reply += b"\x00\x00\x29" + struct.pack("!H", 1232) + query[qend + 5 : qend + 9] + b"\x00\x00"
    return reply


def serve_udp(addr: str, answer: str) -> None:
    fam = socket.AF_INET6 if ":" in addr else socket.AF_INET
    s = socket.socket(fam, socket.SOCK_DGRAM)
    s.bind((addr, 53))
    while True:
        data, peer = s.recvfrom(1500)
        try:
            s.sendto(build_reply(data, answer), peer)
        except Exception:
            pass


def handle_stream(conn, answer: str) -> None:
    try:
        while True:
            hdr = conn.recv(2)
            if len(hdr) < 2:
                return
            (length,) = struct.unpack("!H", hdr)
            data = b""
            while len(data) < length:
                chunk = conn.recv(length - len(data))
                if not chunk:
                    return
                data += chunk
            reply = build_reply(data, answer)
            conn.sendall(struct.pack("!H", len(reply)) + reply)
    except Exception:
        pass
    finally:
        try:
            conn.close()
        except Exception:
            pass


def serve_tcp(addr: str, port: int, answer: str, ctx) -> None:
    fam = socket.AF_INET6 if ":" in addr else socket.AF_INET
    s = socket.socket(fam, socket.SOCK_STREAM)
    s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    s.bind((addr, port))
    s.listen(32)
    while True:
        conn, _ = s.accept()
        if ctx is not None:
            try:
                conn = ctx.wrap_socket(conn, server_side=True)
            except Exception:
                continue
        threading.Thread(target=handle_stream, args=(conn, answer), daemon=True).start()


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--answer", required=True)
    ap.add_argument("--plain", nargs="*", default=[])
    ap.add_argument("--tls", nargs="*", default=[])
    ap.add_argument("--cert")
    ap.add_argument("--key")
    args = ap.parse_args()
    for a in args.plain:
        threading.Thread(target=serve_udp, args=(a, args.answer), daemon=True).start()
        threading.Thread(target=serve_tcp, args=(a, 53, args.answer, None), daemon=True).start()
    if args.tls:
        ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        ctx.load_cert_chain(args.cert, args.key)
        for a in args.tls:
            threading.Thread(target=serve_tcp, args=(a, 853, args.answer, ctx), daemon=True).start()
    threading.Event().wait()


if __name__ == "__main__":
    main()
