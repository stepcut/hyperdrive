"""An oracle for scripts/differential-http1: h11 (python-hyper) as a
server, reading each connection input given on stdin (a 4-octet big-
endian length, then the octets) and printing one line for it: how the
input ended (waiting, closed, rejected), then a tab and method:target:body
in hex for each request it read in full, tab-separated."""
import struct, sys
import h11

def run(data):
    c = h11.Connection(h11.SERVER)
    c.receive_data(data)
    msgs, method, target, body, end = [], None, None, b"", "waiting"
    while True:
        try:
            ev = c.next_event()
        except h11.RemoteProtocolError:
            end = "rejected"
            break
        if ev is h11.NEED_DATA:
            break
        if ev is h11.PAUSED:
            # answer, so that h11 goes on to a pipelined request
            try:
                c.send(h11.Response(status_code=200, headers=[("Content-Length", "0")]))
                c.send(h11.EndOfMessage())
            except h11.LocalProtocolError:
                end = "rejected"
                break
            if c.our_state is h11.MUST_CLOSE or c.their_state is h11.MUST_CLOSE:
                end = "closed"
                break
            c.start_next_cycle()
            continue
        if isinstance(ev, h11.Request):
            method, target, body = bytes(ev.method), bytes(ev.target), b""
        elif isinstance(ev, h11.Data):
            body += bytes(ev.data)
        elif isinstance(ev, h11.EndOfMessage):
            msgs.append(b":".join(x.hex().encode() for x in (method, target, body)).decode())
        elif isinstance(ev, h11.ConnectionClosed):
            end = "closed"
            break
    return "\t".join([end] + msgs)

def main():
    inp, out = sys.stdin.buffer, sys.stdout
    while True:
        header = inp.read(4)
        if len(header) < 4:
            return
        (n,) = struct.unpack(">I", header)
        out.write(run(inp.read(n)) + "\n")
        out.flush()

main()
