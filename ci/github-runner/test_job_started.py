"""Red-case tests for job_started.py (VID-855): faked job environments and
payload files in a temp dir, no live job."""

import io
import json
import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import job_started  # noqa: E402

OWN = {"repository": {"full_name": "vidbina/dotfiles"}}
FORK = {"repository": {"full_name": "someone/dotfiles"}}
ME = {"GITHUB_ACTOR": "vidbina", "GITHUB_TRIGGERING_ACTOR": "vidbina"}
SOMEONE = {"GITHUB_ACTOR": "someone", "GITHUB_TRIGGERING_ACTOR": "someone"}


def owner_push(**overrides):
    env = {"GITHUB_REPOSITORY": "vidbina/dotfiles",
           "GITHUB_EVENT_NAME": "push", **ME}
    env.update(overrides)
    return env


class CheckOrigin(unittest.TestCase):
    def assertRefused(self, env, payload, reason):
        with self.assertRaises(job_started.Refused) as caught:
            job_started.check_origin(env, payload)
        self.assertIn(reason, str(caught.exception))

    def test_owner_push_is_allowed(self):
        job_started.check_origin(owner_push(), OWN)

    def test_other_events_are_refused(self):
        for event in ["workflow_dispatch", "pull_request",
                      "pull_request_target", "schedule", ""]:
            with self.subTest(event=event):
                self.assertRefused(owner_push(GITHUB_EVENT_NAME=event), OWN,
                                   "is not push")

    def test_fork_pr_is_refused(self):
        env = owner_push(GITHUB_EVENT_NAME="pull_request", **SOMEONE)
        self.assertRefused(env, OWN, "is not push")

    def test_push_by_someone_else_is_refused(self):
        self.assertRefused(owner_push(**SOMEONE), OWN, "actor 'someone'")

    def test_rerun_by_someone_else_is_refused(self):
        env = owner_push(GITHUB_TRIGGERING_ACTOR="someone")
        self.assertRefused(env, OWN, "triggering actor 'someone'")

    def test_another_repository_is_refused(self):
        env = owner_push(GITHUB_REPOSITORY="someone/dotfiles")
        self.assertRefused(env, OWN, "repository 'someone/dotfiles'")

    def test_payload_naming_a_fork_is_refused(self):
        self.assertRefused(owner_push(), FORK, "payload does not name")

    def test_payload_without_repository_is_refused(self):
        for payload in [{}, {"repository": "vidbina/dotfiles"},
                        {"repository": {"full_name": 42}}]:
            with self.subTest(payload=payload):
                self.assertRefused(owner_push(), payload,
                                   "payload does not name")

    def test_a_name_elsewhere_in_the_payload_does_not_count(self):
        # The shell guard grepped the raw JSON; a fork's payload that
        # mentions this repo somewhere else must not pass.
        payload = {"repository": {"full_name": "someone/dotfiles"},
                   "head_repo": {"full_name": "vidbina/dotfiles"}}
        self.assertRefused(owner_push(), payload, "payload does not name")

    def test_no_payload_is_refused(self):
        self.assertRefused(owner_push(), None, "no readable event payload")

    def test_empty_environment_is_refused(self):
        self.assertRefused({}, None, "repository ''")


class LoadPayload(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)

    def write(self, name, text):
        path = os.path.join(self.dir.name, name)
        with open(path, "w", encoding="utf-8") as f:
            f.write(text)
        return path

    def test_reads_a_json_object(self):
        path = self.write("own.json", json.dumps(OWN))
        self.assertEqual(job_started.load_payload(path), OWN)

    def test_unreadable_payloads_are_none(self):
        cases = {
            "empty path": "",
            "missing file": os.path.join(self.dir.name, "missing.json"),
            "not json": self.write("bad.json", "{not json"),
            "not an object": self.write("list.json", "[1, 2]"),
        }
        for label, path in cases.items():
            with self.subTest(label):
                self.assertIsNone(job_started.load_payload(path))


class Main(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.own = os.path.join(self.dir.name, "own.json")
        with open(self.own, "w", encoding="utf-8") as f:
            json.dump(OWN, f)

    def run_main(self, env):
        out, err = io.StringIO(), io.StringIO()
        code = job_started.main(env, out, err)
        return code, out.getvalue(), err.getvalue()

    def test_owner_push_exits_zero(self):
        code, out, err = self.run_main(
            owner_push(GITHUB_EVENT_PATH=self.own))
        self.assertEqual(code, 0)
        self.assertIn("allowed push to vidbina/dotfiles by vidbina", out)
        self.assertEqual(err, "")

    def test_refusal_exits_nonzero_with_reason(self):
        code, out, err = self.run_main(
            owner_push(GITHUB_EVENT_PATH=self.own,
                       GITHUB_EVENT_NAME="pull_request"))
        self.assertEqual(code, 1)
        self.assertEqual(out, "")
        self.assertIn("refusing this job: event 'pull_request'", err)

    def test_missing_payload_file_exits_nonzero(self):
        code, _, err = self.run_main(owner_push())
        self.assertEqual(code, 1)
        self.assertIn("no readable event payload", err)


if __name__ == "__main__":
    unittest.main()
