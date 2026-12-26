"""Red-case tests for job_started.py (VID-855), with no live job, no Touch ID
and no real socket.

A fake broker transport stands in for the LaunchAgent and signs with a
software P-256 key made by openssl: the same algorithm and DER format as the
Secure Enclave key.
  - every non-owner event is refused BEFORE the broker is asked (no prompt);
  - an owner push is allowed only with a valid signature over this job;
  - a forged, mismatched, refused, garbled, late or missing answer is
    refused.
"""

import base64
import io
import json
import os
import shutil
import socket
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import job_started  # noqa: E402

OPENSSL = shutil.which("openssl")
needs_openssl = unittest.skipUnless(OPENSSL, "openssl is not on PATH")

OWN = {"repository": {"full_name": "vidbina/dotfiles"}}
FORK = {"repository": {"full_name": "someone/dotfiles"}}
# The owner's push: a hostile head-commit subject (quotes, a newline, shell
# and terminal characters) and five changed files, two of them repeated.
HOSTILE = {
    "repository": {"full_name": "vidbina/dotfiles"},
    "head_commit": {
        "message": "fix: it's \"done\" $(rm -rf ~) `x` \x1b[31m\nsecond line"
    },
    "commits": [
        {"added": ["a.txt"], "removed": [], "modified": ["README.org"]},
        {"added": ["b c.txt"], "removed": ["old.nix"],
         "modified": ["README.org", "a.txt", "z.sh"]},
    ],
}
ME = {"GITHUB_ACTOR": "vidbina", "GITHUB_TRIGGERING_ACTOR": "vidbina"}
SOMEONE = {"GITHUB_ACTOR": "someone", "GITHUB_TRIGGERING_ACTOR": "someone"}
JOB = {"GITHUB_REF": "refs/heads/main",
       "GITHUB_SHA": "2b94976fdf27feba91965cb959d34cf5df40440b"}


def owner_push(**overrides):
    env = {"GITHUB_REPOSITORY": "vidbina/dotfiles",
           "GITHUB_EVENT_NAME": "push", **ME, **JOB}
    env.update(overrides)
    return env


def openssl(*args, data=None):
    return subprocess.run([OPENSSL, *args], input=data, check=True,
                          capture_output=True).stdout


class FakeBroker:
    """Stands in for the broker's socket: records requests, answers by mode.
    """

    def __init__(self, mode, keys):
        self.mode = mode
        self.keys = keys
        self.requests = []

    def sign(self, key, data):
        signature = openssl("dgst", "-sha256", "-sign", key, data=data)
        return base64.b64encode(signature) + b"\n"

    def __call__(self, request):
        self.requests.append(request)
        if self.mode == "approve":
            return self.sign(self.keys["good"], request)
        if self.mode == "other-key":
            return self.sign(self.keys["other"], request)
        if self.mode == "other-job":
            forged = request.replace(b"\nsha=2", b"\nsha=0")
            return self.sign(self.keys["good"], forged)
        if self.mode == "deny":
            return b"ERR not approved\n"
        if self.mode == "garbage":
            return b"this is not a signature\n"
        if self.mode == "empty":
            return b""
        if self.mode == "ignore":
            raise TimeoutError("no answer in time")
        if self.mode == "unreachable":
            raise ConnectionRefusedError("no broker")
        raise AssertionError(f"unknown mode {self.mode}")

    @property
    def asked(self):
        return bool(self.requests)


class Fixture(unittest.TestCase):
    """A temp dir with payload files and, if openssl exists, two keys."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = tmp.name
        self.payloads = {}
        for name, payload in [("own", OWN), ("fork", FORK),
                              ("hostile", HOSTILE)]:
            path = os.path.join(self.dir, f"{name}.json")
            with open(path, "w", encoding="utf-8") as f:
                json.dump(payload, f)
            self.payloads[name] = path
        self.keys = {}
        if OPENSSL:
            for name in ("good", "other"):
                key = os.path.join(self.dir, f"{name}.key")
                openssl("ecparam", "-name", "prime256v1", "-genkey",
                        "-noout", "-out", key)
                self.keys[name] = key
            self.pubkey = os.path.join(self.dir, "good.pub")
            openssl("ec", "-in", self.keys["good"], "-pubout",
                    "-out", self.pubkey)
        else:
            self.pubkey = os.path.join(self.dir, "missing.pub")

    def config(self, **overrides):
        config = {"openssl": OPENSSL or "", "socket": "/fake/broker.sock",
                  "pubkey": self.pubkey, "wait": 2}
        config.update(overrides)
        return ["--" + k + "=" + str(v) for k, v in config.items()]

    def run_main(self, env, mode="approve", **config):
        broker = FakeBroker(mode, self.keys)
        out, err = io.StringIO(), io.StringIO()
        code = job_started.main(self.config(**config), env, out, err,
                                transport=broker)
        return code, broker, out.getvalue(), err.getvalue()


class RefusedBeforeAsking(Fixture):
    """Every non-owner case is refused before any prompt."""

    def assertRefusedUnasked(self, env, reason, **config):
        code, broker, _, err = self.run_main(env, **config)
        self.assertEqual(code, 1, err)
        self.assertFalse(broker.asked, "the broker was asked")
        self.assertIn(reason, err)

    def own(self, **overrides):
        return owner_push(GITHUB_EVENT_PATH=self.payloads["own"],
                          **overrides)

    def test_owner_dispatch(self):
        self.assertRefusedUnasked(
            self.own(GITHUB_EVENT_NAME="workflow_dispatch"), "is not push")

    def test_fork_pull_request(self):
        self.assertRefusedUnasked(
            self.own(GITHUB_EVENT_NAME="pull_request", **SOMEONE),
            "is not push")

    def test_owners_pull_request(self):
        self.assertRefusedUnasked(
            self.own(GITHUB_EVENT_NAME="pull_request"), "is not push")

    def test_pull_request_target(self):
        self.assertRefusedUnasked(
            self.own(GITHUB_EVENT_NAME="pull_request_target"),
            "is not push")

    def test_push_by_someone_else(self):
        self.assertRefusedUnasked(self.own(**SOMEONE), "actor 'someone'")

    def test_rerun_by_someone_else(self):
        self.assertRefusedUnasked(
            self.own(GITHUB_TRIGGERING_ACTOR="someone"),
            "triggering actor 'someone'")

    def test_another_repository(self):
        self.assertRefusedUnasked(
            self.own(GITHUB_REPOSITORY="someone/dotfiles"),
            "repository 'someone/dotfiles'")

    def test_payload_names_a_fork(self):
        self.assertRefusedUnasked(
            owner_push(GITHUB_EVENT_PATH=self.payloads["fork"]),
            "payload does not name")

    def test_no_event_payload(self):
        self.assertRefusedUnasked(owner_push(), "no readable event payload")

    def test_no_pinned_key(self):
        self.assertRefusedUnasked(
            self.own(), "no approval key is pinned",
            pubkey=os.path.join(self.dir, "missing.pub"))

    def test_empty_pinned_key(self):
        empty = os.path.join(self.dir, "empty.pub")
        open(empty, "w").close()
        self.assertRefusedUnasked(self.own(), "no approval key is pinned",
                                  pubkey=empty)

    def test_no_approval_tooling(self):
        self.assertRefusedUnasked(self.own(), "approval tooling is missing",
                                  openssl="")

    def test_openssl_not_executable(self):
        self.assertRefusedUnasked(self.own(), "approval tooling is missing",
                                  openssl=self.payloads["own"])

    def test_no_socket(self):
        self.assertRefusedUnasked(self.own(), "no approval socket",
                                  socket="")

    def test_empty_environment(self):
        self.assertRefusedUnasked({}, "repository ''")


@needs_openssl
class OwnerPush(Fixture):
    """The owner's push: asked, and allowed only with a valid signature."""

    def push(self, mode):
        env = owner_push(GITHUB_EVENT_PATH=self.payloads["hostile"])
        return self.run_main(env, mode)

    def assertAskedAndRefused(self, mode, reason):
        code, broker, _, err = self.push(mode)
        self.assertEqual(code, 1)
        self.assertTrue(broker.asked)
        self.assertIn(reason, err)

    def test_touch_id_pressed(self):
        code, broker, out, err = self.push("approve")
        self.assertEqual(code, 0, err)
        self.assertTrue(broker.asked)
        self.assertIn("waiting up to 2s for Touch ID", out)
        self.assertIn("approved on the Mac", out)

    def test_touch_id_cancelled(self):
        self.assertAskedAndRefused("deny", "not approved: ERR not approved")

    def test_prompt_ignored(self):
        self.assertAskedAndRefused("ignore", "no answer in time")

    def test_broker_unreachable(self):
        self.assertAskedAndRefused("unreachable", "broker is unreachable")

    def test_forged_answer_from_another_key(self):
        self.assertAskedAndRefused("other-key", "does not match")

    def test_forged_answer_for_another_job(self):
        self.assertAskedAndRefused("other-job", "does not match")

    def test_answer_that_is_not_a_signature(self):
        self.assertAskedAndRefused("garbage", "not a signature")

    def test_empty_answer(self):
        self.assertAskedAndRefused("empty", "not approved")

    def test_what_is_shown_is_what_is_signed(self):
        _, broker, _, _ = self.push("approve")
        lines = broker.requests[0].decode().split("\n")
        self.assertEqual(lines[-1], "", "message ends with a newline")
        self.assertEqual(len(lines), 10, "nine fields, second line dropped")
        self.assertEqual(lines[0], "github-runner-approval-v1")
        self.assertRegex(lines[1], r"^nonce=[0-9a-f]{32}$")
        self.assertIn("repo=vidbina/dotfiles", lines)
        self.assertIn("ref=refs/heads/main", lines)
        self.assertIn("sha=2b94976fdf27feba91965cb959d34cf5df40440b", lines)
        self.assertIn("actor=vidbina", lines)
        self.assertIn("subject=fix: it?s ?done? ?(rm -rf ?) ?x? ??31m",
                      lines)
        self.assertIn("nfiles=5", lines)
        self.assertIn("paths=README.org a.txt b?c.txt", lines)

    def test_every_job_gets_a_fresh_nonce(self):
        _, first, _, _ = self.push("approve")
        _, second, _, _ = self.push("approve")
        self.assertNotEqual(first.requests[0], second.requests[0])


class PromptFacts(unittest.TestCase):
    def test_hostile_subject_is_cleaned_to_one_line(self):
        subject, _, _ = job_started.prompt_facts(HOSTILE)
        self.assertEqual(subject, "fix: it?s ?done? ?(rm -rf ?) ?x? ??31m")

    def test_files_are_unique_sorted_and_only_three_shown(self):
        _, nfiles, paths = job_started.prompt_facts(HOSTILE)
        self.assertEqual(nfiles, 5)
        self.assertEqual(paths, "README.org a.txt b?c.txt")

    def test_long_values_are_capped(self):
        payload = {"head_commit": {"message": "x" * 200},
                   "commits": [{"added": ["d/" * 50 + "f"]}]}
        subject, _, paths = job_started.prompt_facts(payload)
        self.assertEqual(len(subject), job_started.SUBJECT_MAX)
        self.assertEqual(len(paths), job_started.PATH_MAX)

    def test_a_payload_without_commits_shows_nothing(self):
        self.assertEqual(job_started.prompt_facts(OWN), ("", 0, ""))

    def test_malformed_lists_are_refused(self):
        for payload in [{"commits": "a.txt"}, {"commits": ["a.txt"]},
                        {"commits": [{"added": "a.txt"}]},
                        {"commits": [{"added": [1]}]},
                        {"head_commit": "msg"},
                        {"head_commit": {"message": 1}}]:
            with self.subTest(payload=payload):
                with self.assertRaises(job_started.Refused):
                    job_started.prompt_facts(payload)

    def test_message_fields_match_the_broker(self):
        message = job_started.build_message(
            "ab" * 16, owner_push(), ("s", 1, "p"))
        self.assertEqual(message.split("\n")[0], "github-runner-approval-v1")
        self.assertTrue(message.endswith("paths=p\n"))


class SignatureFrom(unittest.TestCase):
    def test_base64_reply_is_decoded(self):
        sig = job_started.signature_from(b"AAEC\n")
        self.assertEqual(sig, b"\x00\x01\x02")

    def test_refusals(self):
        for reply in [b"", b"\n", b"ERR not approved\n", b"not base64!",
                      b"=="]:
            with self.subTest(reply=reply):
                with self.assertRaises(job_started.Refused):
                    job_started.signature_from(reply)


class FakeSocket:
    """Records calls; recv hands out the scripted chunks."""

    def __init__(self, chunks, connect_error=None):
        self.chunks = list(chunks)
        self.connect_error = connect_error
        self.calls = []
        self.sent = b""

    def __call__(self, family, kind):
        self.calls.append(("socket", family, kind))
        return self

    def settimeout(self, value):
        self.calls.append(("settimeout", value))

    def connect(self, path):
        self.calls.append(("connect", path))
        if self.connect_error:
            raise self.connect_error

    def sendall(self, data):
        self.sent += data

    def shutdown(self, how):
        self.calls.append(("shutdown", how))

    def recv(self, size):
        return self.chunks.pop(0) if self.chunks else b""

    def close(self):
        self.calls.append(("close",))


class Transport(unittest.TestCase):
    def test_sends_closes_the_write_side_and_reads_to_eof(self):
        fake = FakeSocket([b"AB", b"CD\n"])
        transport = job_started.unix_socket_transport(
            "/fake.sock", 5, socket_factory=fake)
        self.assertEqual(transport(b"hello"), b"ABCD\n")
        self.assertEqual(fake.sent, b"hello")
        self.assertIn(("connect", "/fake.sock"), fake.calls)
        self.assertIn(("shutdown", socket.SHUT_WR), fake.calls)
        self.assertEqual(fake.calls[-1], ("close",))
        self.assertEqual(fake.calls[0],
                         ("socket", socket.AF_UNIX, socket.SOCK_STREAM))

    def test_the_wait_is_a_total_deadline(self):
        ticks = iter([0, 1, 7])
        fake = FakeSocket([b"A", b"B"])
        transport = job_started.unix_socket_transport(
            "/fake.sock", 5, socket_factory=fake, clock=lambda: next(ticks))
        with self.assertRaises(TimeoutError):
            transport(b"x")
        self.assertEqual(fake.calls[-1], ("close",))

    def test_a_huge_reply_is_cut_off(self):
        fake = FakeSocket([b"A" * 5000])
        transport = job_started.unix_socket_transport(
            "/fake.sock", 5, socket_factory=fake)
        with self.assertRaises(OSError):
            transport(b"x")

    def test_connect_errors_become_unreachable(self):
        fake = FakeSocket([], connect_error=FileNotFoundError("gone"))
        transport = job_started.unix_socket_transport(
            "/fake.sock", 5, socket_factory=fake)
        with self.assertRaises(job_started.Refused) as caught:
            job_started.ask_broker(transport, "message")
        self.assertIn("unreachable", str(caught.exception))


@needs_openssl
class Verify(Fixture):
    def sign(self, key, message):
        return openssl("dgst", "-sha256", "-sign", key,
                       data=message.encode())

    def test_good_signature(self):
        sig = self.sign(self.keys["good"], "m\n")
        self.assertTrue(job_started.verify(OPENSSL, self.pubkey, "m\n", sig))

    def test_other_key_or_other_message(self):
        good = self.sign(self.keys["good"], "m\n")
        other = self.sign(self.keys["other"], "m\n")
        self.assertFalse(
            job_started.verify(OPENSSL, self.pubkey, "n\n", good))
        self.assertFalse(
            job_started.verify(OPENSSL, self.pubkey, "m\n", other))


if __name__ == "__main__":
    unittest.main()
