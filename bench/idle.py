"""Open N idle connections to a server, report its RSS growth per connection,
then check it still answers quickly. Usage: idle.py PORT PID N [MODE]

MODE (default plain):
  plain       TCP connections that send nothing
  tcp-on-tls  the same to a TLS listener: waiting for a ClientHello,
              within the handshake timeout
  tls         TLS handshakes (ALPN http/1.1), then nothing
  h2          TLS handshakes (ALPN h2), the client preface and SETTINGS
              sent, the server's read and acknowledged, then nothing
"""
import socket, ssl, sys, time

port, pid, n = int(sys.argv[1]), int(sys.argv[2]), int(sys.argv[3])
mode = sys.argv[4] if len(sys.argv) > 4 else "plain"
secure = mode != "plain"

def rss_kib():
    for line in open(f"/proc/{pid}/status"):
        if line.startswith("VmRSS:"):
            return int(line.split()[1])

def tls_context(alpn):
    ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_CLIENT)
    ctx.check_hostname = False
    ctx.verify_mode = ssl.CERT_NONE
    ctx.set_alpn_protocols([alpn])
    return ctx

h1 = tls_context("http/1.1")
h2 = tls_context("h2")
# the client preface and an empty SETTINGS frame
preface = b"PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" + b"\x00\x00\x00\x04\x00\x00\x00\x00\x00"
settings_ack = b"\x00\x00\x00\x04\x01\x00\x00\x00\x00"

def connect():
    # TCP_NODELAY, as real clients set it: without it the first write after
    # the handshake waits for the server's delayed ACK (40 ms) when the
    # server sends nothing after its Finished, as hyperdrive (no tickets)
    s = socket.create_connection(("127.0.0.1", port))
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
    return s

def open_one():
    s = connect()
    if mode == "tls":
        s = h1.wrap_socket(s, server_hostname="localhost")
    elif mode == "h2":
        s = h2.wrap_socket(s, server_hostname="localhost")
        assert s.selected_alpn_protocol() == "h2"
        s.sendall(preface)
        s.recv(65536)  # the server's SETTINGS (and its ACK, if it came)
        s.sendall(settings_ack)  # else the server ends it (SETTINGS_TIMEOUT)
    return s

before = rss_kib()
start = time.monotonic()
conns = [open_one() for _ in range(n)]
opened = time.monotonic() - start
time.sleep(2)
after = rss_kib()
# timed from the connect: at a server's connection limit, the wait for a
# slot is part of what the request costs
start = time.monotonic()
s = connect()
if secure:
    s = h1.wrap_socket(s, server_hostname="localhost")
s.sendall(b"GET / HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n")
reply = b""
while True:
    try:
        b = s.recv(65536)
    except ssl.SSLError:
        break
    if not b:
        break
    reply += b
took = time.monotonic() - start
print(f"{n} idle connections ({mode}, opened in {opened:.1f} s): RSS {before} KiB -> {after} KiB, "
      f"{(after - before) * 1024 / n:.0f} bytes each; "
      f"a request alongside them took {took * 1000:.1f} ms ({reply.split(b' ')[1].decode()})")
for c in conns:
    c.close()
