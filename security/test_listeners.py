import io
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

import listeners
from testsupport import mode_of, write_stub

TCP = """\
COMMAND     PID  USER   FD   TYPE DEVICE SIZE/OFF NODE NAME
cupsd       100  root   5u  IPv6 0x1      0t0  TCP [::1]:631 (LISTEN)
sshd        101  root   3u  IPv4 0x2      0t0  TCP *:22 (LISTEN)
ControlCenter 102 me    9u  IPv4 0x3      0t0  TCP 192.168.1.5:7000 (LISTEN)
postgres    103  me     7u  IPv4 0x4      0t0  TCP 127.0.0.1:5432 (LISTEN)
Chrome      104  me    20u  IPv4 0x5      0t0  TCP *:51234 (LISTEN)
"""

UDP = """\
COMMAND     PID  USER   FD   TYPE DEVICE SIZE/OFF NODE NAME
mDNSResponder 200 _mdns 7u IPv4 0x6      0t0  UDP *:5353
Chrome      201  me    30u  IPv4 0x7      0t0  UDP 10.0.0.2:50000->1.2.3.4:443
launchd     202  root  10u  IPv4 0x8      0t0  UDP *:*
"""


class Normalize(unittest.TestCase):
    def test_scope_and_port_per_line(self):
        self.assertEqual(
            listeners.normalize(TCP, "tcp"),
            [
                "tcp cupsd loopback 631",
                "tcp sshd all 22",
                "tcp ControlCenter addr 7000",
                "tcp postgres loopback 5432",
                "tcp Chrome all eph",
            ],
        )

    def test_connected_and_portless_sockets_are_skipped(self):
        self.assertEqual(listeners.normalize(UDP, "udp"), ["udp mDNSResponder all 5353"])

    def test_ephemeral_boundary(self):
        rows = "HEADER\nx 1 u 1u IPv4 0 0 TCP *:49151 (LISTEN)\nx 1 u 1u IPv4 0 0 TCP *:49152 (LISTEN)\n"
        self.assertEqual(listeners.normalize(rows, "tcp"), ["tcp x all 49151", "tcp x all eph"])

    def test_short_rows_are_ignored(self):
        self.assertEqual(listeners.normalize("HEADER\ngarbage line\n", "tcp"), [])


class Main(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = Path(self.tmp.name)
        (root / "bin").mkdir()
        (root / "fix").mkdir()
        (root / "fix" / "tcp").write_text(TCP)
        (root / "fix" / "udp").write_text(UDP)
        self.root = root
        self.env = {"LSOF": write_stub(root / "bin", "lsof", "print((fix / ('tcp' if '-iTCP' in args else 'udp')).read_text(), end='')")}

    def tearDown(self):
        self.tmp.cleanup()

    def test_writes_a_sorted_world_readable_file(self):
        out = self.root / "logs" / "listeners.txt"
        self.assertEqual(listeners.main([str(out)], self.env), 0)
        lines = out.read_text().splitlines()
        self.assertEqual(lines, sorted(lines))
        self.assertIn("udp mDNSResponder all 5353", lines)
        self.assertEqual(mode_of(out), 0o644)
        self.assertEqual(mode_of(out.parent), 0o755)
        self.assertEqual([p.name for p in out.parent.iterdir()], ["listeners.txt"])

    def test_prints_without_a_path(self):
        buf = io.StringIO()
        with redirect_stdout(buf):
            self.assertEqual(listeners.main([], self.env), 0)
        self.assertIn("tcp sshd all 22\n", buf.getvalue())


if __name__ == "__main__":
    unittest.main()
