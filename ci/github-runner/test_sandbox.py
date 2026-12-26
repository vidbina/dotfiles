"""Tests for sandbox.sb (VID-855, VID-857), macOS only.

The one test in this folder that uses real Unix sockets, because only the
kernel can show what the profile refuses. It creates a scratch dir of its
own, points the profile's parameters at stand-ins inside it, and removes it
afterwards: never the real /private/tmp at large, never the real CUAService
socket, never the broker's socket or the runner's directories.

  - inside the sandbox, the home, temp and CUAService stand-ins can't be
    listed, read or written, and their sockets can't be connected to;
  - the CUAService rule holds on its own, outside the temp rule;
  - reaching them through a symlinked spelling (like /tmp) is refused too;
  - an unrelated dir and socket still work inside the sandbox.
"""

import os
import shutil
import socket
import subprocess
import sys
import tempfile
import threading
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
PROFILE = os.path.join(HERE, "sandbox.sb")
SANDBOX_EXEC = "/usr/bin/sandbox-exec"
CONNECT = "import socket, sys; socket.socket(socket.AF_UNIX).connect(sys.argv[1])"


@unittest.skipUnless(sys.platform == "darwin" and os.access(SANDBOX_EXEC, os.X_OK),
                     "sandbox-exec is macOS only")
class Sandbox(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        # Short and canonical: socket paths are limited to 104 bytes, and
        # sandbox rules match resolved paths (/private/tmp, not /tmp).
        cls.t = os.path.realpath(tempfile.mkdtemp(prefix="sbt.", dir="/tmp"))
        cls.servers = []
        for d in ("home", "tmp", "cua", "other"):
            os.mkdir(os.path.join(cls.t, d))
            with open(os.path.join(cls.t, d, "file"), "w") as f:
                f.write("secret\n")
            cls.servers.append(cls.serve(os.path.join(cls.t, d, "s")))
        os.symlink(os.path.join(cls.t, "cua"), os.path.join(cls.t, "link-to-cua"))

    @classmethod
    def tearDownClass(cls):
        for server in cls.servers:
            server.close()
        shutil.rmtree(cls.t, ignore_errors=True)

    @staticmethod
    def serve(path):
        server = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        server.bind(path)
        server.listen(8)

        def accept():
            while True:
                try:
                    conn, _ = server.accept()
                except OSError:
                    return
                conn.close()

        threading.Thread(target=accept, daemon=True).start()
        return server

    def p(self, *parts):
        return os.path.join(self.t, *parts)

    def params(self, tmp="tmp"):
        return ["-D", f"HOME_ROOT={self.p('home')}",
                "-D", f"TMP_ROOT={self.p(tmp)}",
                "-D", f"CUA_DIR={self.p('cua')}"]

    def run_cmd(self, cmd, sandboxed=True, tmp="tmp"):
        if sandboxed:
            cmd = [SANDBOX_EXEC, "-f", PROFILE, *self.params(tmp), *cmd]
        return subprocess.run(cmd, stdout=subprocess.DEVNULL,
                              stderr=subprocess.DEVNULL).returncode == 0

    def connect(self, path):
        return [sys.executable, "-I", "-c", CONNECT, path]

    def assertAllowed(self, cmd, **kw):
        self.assertTrue(self.run_cmd(cmd, **kw), f"refused: {cmd}")

    def assertRefused(self, cmd, **kw):
        self.assertFalse(self.run_cmd(cmd, **kw), f"allowed: {cmd}")

    def test_stand_ins_work_outside_the_sandbox(self):
        # So a refusal below is the sandbox, not a broken fixture.
        self.assertAllowed(["/bin/cat", self.p("cua", "file")], sandboxed=False)
        self.assertAllowed(self.connect(self.p("cua", "s")), sandboxed=False)

    def test_unrelated_paths_still_work(self):
        self.assertAllowed(["/bin/cat", self.p("other", "file")])
        self.assertAllowed(["/usr/bin/touch", self.p("other", "new")])
        self.assertAllowed(self.connect(self.p("other", "s")))

    def test_home_is_refused(self):
        self.assertRefused(["/bin/cat", self.p("home", "file")])
        self.assertRefused(["/bin/ls", self.p("home")])

    def test_temp_is_refused(self):
        self.assertRefused(["/bin/cat", self.p("tmp", "file")])
        self.assertRefused(["/usr/bin/touch", self.p("tmp", "new")])
        self.assertRefused(self.connect(self.p("tmp", "s")))

    def test_cuaservice_is_refused(self):
        self.assertRefused(["/bin/ls", self.p("cua")])
        self.assertRefused(["/bin/cat", self.p("cua", "file")])
        self.assertRefused(["/usr/bin/touch", self.p("cua", "new")])
        self.assertRefused(self.connect(self.p("cua", "s")))

    def test_cuaservice_through_a_symlink_is_refused(self):
        self.assertRefused(["/bin/cat", self.p("link-to-cua", "file")])
        self.assertRefused(self.connect(self.p("link-to-cua", "s")))

    def test_cuaservice_rule_holds_when_temp_is_loosened(self):
        # A later loosening: the temp rule points somewhere else.
        self.assertAllowed(["/bin/cat", self.p("tmp", "file")], tmp="nowhere")
        self.assertRefused(["/bin/cat", self.p("cua", "file")], tmp="nowhere")
        self.assertRefused(self.connect(self.p("cua", "s")), tmp="nowhere")


if __name__ == "__main__":
    unittest.main()
