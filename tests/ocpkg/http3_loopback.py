"""Run a TLS-verified Webs HTTP/3 exchange on loopback. Requires aioquic."""
import asyncio
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile

from aioquic.asyncio import connect, QuicConnectionProtocol
from aioquic.h3.connection import H3_ALPN, H3Connection
from aioquic.h3.events import HeadersReceived, DataReceived, DatagramReceived
from aioquic.quic.configuration import QuicConfiguration
from aioquic.quic.events import ConnectionTerminated, StreamReset


class Peer(QuicConnectionProtocol):
    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)
        self.http = H3Connection(self._quic, enable_webtransport=True)
        self.events = asyncio.Queue()

    def quic_event_received(self, event):
        if isinstance(event, (ConnectionTerminated, StreamReset)):
            self.events.put_nowait(event)
        for frame in self.http.handle_event(event):
            self.events.put_nowait(frame)

    async def receive(self):
        event = await asyncio.wait_for(self.events.get(), timeout=5)
        if isinstance(event, (ConnectionTerminated, StreamReset)):
            raise RuntimeError(event)
        return event

    def request(self, method, extra=()):
        stream = self._quic.get_next_available_stream_id()
        self.http.send_headers(stream, [
            (b":method", method), (b":scheme", b"https"),
            (b":authority", b"localhost"), (b":path", b"/"), *extra,
        ])
        return stream

    async def post(self, size):
        stream = self.request(b"POST")
        self.http.send_data(stream, b"ab", end_stream=False)
        self.transmit()
        self.http.send_data(stream, b"cdef"[:size - 2], end_stream=True)
        self.transmit()
        status = None
        data = b""
        while True:
            frame = await self.receive()
            assert frame.stream_id == stream, frame
            if isinstance(frame, HeadersReceived):
                status = dict(frame.headers)[b":status"]
            if isinstance(frame, DataReceived):
                data += frame.data
            if frame.stream_ended:
                break
        print("POST", size, status, data, flush=True)
        assert (status, data) == ((b"200", b"abcd") if size == 4 else (b"413", b""))

    async def heartbeats(self, output):
        session = self.request(b"CONNECT", [
            (b":protocol", b"webtransport"), (b"origin", b"https://localhost"),
        ])
        self.transmit()
        opened = await self.receive()
        assert isinstance(opened, HeadersReceived) and opened.stream_id == session, opened
        assert dict(opened.headers)[b":status"] == b"200", opened
        channel = self.http.create_webtransport_stream(session_id=session)
        self._quic.send_stream_data(channel, b"ready")
        self.transmit()
        marker = await asyncio.wait_for(output.readline(), timeout=5)
        assert marker.strip() == b"HEARTBEATS", marker
        # A single session lets us check all widths, including non-minimal encodings.
        for tag, n in enumerate((1, 2, 4, 8)):
            prefix = (tag << (n * 8 - 2) | (session // 4)).to_bytes(n, "big")
            payload = bytes([n]) + b"h3!"
            self._quic.send_datagram_frame(prefix + payload)
            self.transmit()
            reply = await self.receive()
            assert isinstance(reply, DatagramReceived), reply
            assert (reply.stream_id, reply.data) == (session, payload), reply
            print(f"heartbeat with {n}-byte prefix", reply, flush=True)
        self._quic.send_stream_data(channel, b"", end_stream=True)
        self.transmit()


async def exercise(proc):
    line = await proc.stdout.readline()
    while line and not line.startswith(b"PORT "):
        print(line.decode().rstrip())
        line = await proc.stdout.readline()
    if not line:
        raise RuntimeError("listener exited before announcing a port")
    port = int(line.split()[1])
    cert = await proc.stdout.readuntil(b"-----END CERTIFICATE-----\n")
    cfg = QuicConfiguration(is_client=True, alpn_protocols=H3_ALPN, server_name="localhost",
                            max_datagram_frame_size=65536)
    cfg.load_verify_locations(cadata=cert)
    async with connect("127.0.0.1", port, configuration=cfg, create_protocol=Peer) as peer:
        await peer.post(4)
        await peer.post(5)
        await peer.heartbeats(proc.stdout)


async def main(tool):
    with tempfile.TemporaryDirectory(prefix="webs-h3-") as root:
        subprocess.run([tool, "init", "loopback"], cwd=root, check=True, timeout=60)
        subprocess.run([tool, "add", "webs-http3", "arc-unix", "webs"],
                       cwd=root, check=True, timeout=90)
        shutil.copyfile(Path(__file__).with_suffix(".ml"), Path(root) / "src" / "main.ml")
        proc = await asyncio.create_subprocess_exec(
            tool, "run", cwd=root, start_new_session=True,
            stdin=asyncio.subprocess.PIPE, stdout=asyncio.subprocess.PIPE)
        try:
            await asyncio.wait_for(exercise(proc), timeout=90)
        finally:
            proc.stdin.close()
            try:
                await asyncio.wait_for(proc.wait(), timeout=8)
            except asyncio.TimeoutError:
                os.killpg(proc.pid, signal.SIGKILL)
                await proc.wait()
        assert proc.returncode == 0, proc.returncode
        print("PASS TLS-verified HTTP/3 body limits and WebTransport datagrams")


if __name__ == "__main__":
    asyncio.run(main(Path(sys.argv[1]).resolve()))
