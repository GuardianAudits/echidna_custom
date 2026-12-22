#!/usr/bin/env python3
"""Tests of --cluster-sync and --cluster-note, with the stand-in hosts of
launch_test.py. The suite is a git checkout made for each test.
usage: sync_test.py ECHIDNA [test names]"""
import glob, json, os, re, shutil, subprocess, unittest

import launch_test
from launch_test import ECHIDNA, HERE, Hosts


class Sync(Hosts):
    def setUp(self):
        super().setUp()
        shutil.rmtree(self.suite)
        shutil.copytree(os.path.join(HERE, "sync-suite"), self.suite)
        with open(os.path.join(self.suite, ".gitignore"), "w") as f:
            f.write("crytic-export/\nignored/\n")
        os.mkdir(os.path.join(self.suite, "ignored"))
        open(os.path.join(self.suite, "ignored/dependency"), "w").close()
        self.git("init", "-q")
        self.first = self.commit("first")

    def git(self, *args):
        return subprocess.run(["git", "-c", "user.name=test", "-c", "user.email=test@localhost", *args], cwd=self.suite,
                              check=True, capture_output=True, text=True).stdout.strip()

    def commit(self, message):
        self.git("add", "-A")
        self.git("commit", "-q", "-m", message)
        return self.git("rev-parse", "HEAD")

    def edit(self, name, *changes):
        path = os.path.join(self.suite, name)
        with open(path) as f:
            text = f.read()
        for old, new in changes:
            self.assertEqual(text.count(old), 1, old)
            text = text.replace(old, new)
        with open(path, "w") as f:
            f.write(text)

    def start(self, *extra):
        r = self.launch(*extra, prefix="sync-", file="sync.sol", contract="Sync")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        return self.manifest()["run"]

    def sync(self, run, *args):
        return self.control("--cluster-sync", run, *args)

    def current(self, run):
        with open(os.path.join(self.runs, run, "run.json")) as f:
            m = json.load(f)
        return m, os.path.join(self.runs, run) if m["generation"] == 1 else os.path.join(self.runs, run, "g%d" % m["generation"])

    def status(self, run):
        """The hub's own status, of the generation that runs now."""
        with open(os.path.join(self.current(run)[1], "hub/status.json")) as f:
            return json.load(f)

    def reasons(self, run):
        return sorted(g["reason"] for g in self.status(run)["breaks"])

    def groups(self, run):
        """What --cluster-status shows: reason -> (number, first word of the state line, whole block)."""
        out = self.control("--cluster-status", run).stdout
        blocks = re.findall(r"^  [0-9a-f]{16}  .*(?:\n      .*)*", out, re.M)
        return out, {re.search(r"\): (.*?)  \(", b)[1]: b for b in blocks}

    def shard_pids(self, m):
        return sorted(open(os.path.join(s["dir"], "pid")).read().strip() for s in m["shards"])

    def assert_untouched(self, run, before):
        m, base = self.current(run)
        self.assertEqual(m, before)
        self.assertEqual(self.shard_pids(m), self.pids_before)
        status = self.control("--cluster-status", run)
        self.assertEqual((status.returncode, status.stdout.count(" running ")), (0, len(m["shards"])), status.stdout)
        # nothing of the attempt is left
        self.assertEqual(glob.glob(os.path.join(self.runs, run, "g*")), [])
        self.assertFalse(os.path.exists(os.path.join(self.runs, run, "syncing")))
        for s in m["shards"]:
            self.assertEqual(glob.glob(os.path.join(os.path.dirname(s["dir"]), run + "-g*")), [])

    def test_a_sync_replays_the_breaks_and_back(self):
        for h in ("one", "two"):
            self.host(h)
        self.write_pool("one", "two")
        run = self.start()
        self.eventually("all breaks", lambda: self.reasons(run) == ["A-01: alpha", "B-01: beta", "C-01: gamma"], 90)
        self.eventually("sequences", lambda: self.status(run)["sequences"] > 1, 60)
        old, old_base = self.current(run)
        self.assertEqual(old["commit"], self.first)

        # alpha is exempted, beta stays, gamma fails for another reason
        self.edit("sync.sol", ("version = 1", "version = 2"), ("bool ok = x % 2 == 1;", "bool ok = x % 2 == 1 || version == 2;"),
                  ("C-01: gamma", "C-02: gamma, renamed"))
        second = self.commit("second")
        r = self.sync(run)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertRegex(r.stdout, r"the shards were not fuzzing for up to \d+ seconds")
        self.assertRegex(r.stdout, r"[1-9]\d* shared sequences go back to the shards")
        new, base = self.current(run)
        self.assertEqual((new["generation"], new["commit"]), (2, second))
        self.assertEqual([(s["name"], s["host"]) for s in new["shards"]], [(s["name"], s["host"]) for s in old["shards"]])
        self.assertTrue(self.status(run)["hub"].startswith("g2-" + second[:12]))
        self.assertNotEqual(self.status(run)["reference"]["stateHash"], json.load(open(old_base + "/hub/status.json"))["reference"]["stateHash"])
        # what git ignores comes along, as it may be needed to compile
        self.assertTrue(os.path.exists(os.path.join(new["shards"][0]["dir"], "suite/ignored/dependency")))

        out, groups = self.groups(run)
        self.assertRegex(out, r"\nbreaks: 4 \(1 changed, 1 not reproduced, 2 open\)\n")
        self.assertRegex(groups["A-01: alpha"], r"not reproduced on %s: the last call succeeds, it still executes the line of the check" % second[:12])
        self.assertNotIn("\n", groups["B-01: beta"])
        self.assertRegex(groups["C-01: gamma"], r"changed on .*the same calls fail with: C-02: gamma, renamed, see [0-9a-f]{16}")
        self.assertRegex(groups["C-02: gamma, renamed"], r"open on .*came from [0-9a-f]{16}")

        # the corpora went along, and the old sequences are proven again
        for o, n in zip(old["shards"], new["shards"]):
            corpus = "suite/corpus-" + n["name"][0] + "/coverage/*.txt"
            names = lambda s: {os.path.basename(p) for p in glob.glob(os.path.join(s["dir"], corpus))}
            self.assertTrue(names(o) and names(o) <= names(n), (names(o), names(n)))
        count = lambda name: sum(s["stats"]["counters"][name] for s in self.status(run)["shards"].values())
        self.eventually("old sequences replayed", lambda: count("rechecked") > 0)
        self.eventually("sequences of the new build", lambda: self.status(run)["sequences"] > 0)
        # and the results of the old build are here
        self.assertTrue(glob.glob(os.path.join(old_base, "results/1-a/suite/corpus-1/covered.*.txt")))

        # a shard of the old build that finds the way to the new hub
        s = old["shards"][0]
        section = json.load(open(os.path.join(s["dir"], "section.json")))
        section.update(hub="ws://127.0.0.1:%d" % new["hubPort"], shard="stray", tokenFile=os.path.join(base, "token"), stateDir="../stray")
        with open(os.path.join(s["dir"], "stray.json"), "w") as f:
            json.dump(section, f)
        stray = subprocess.Popen(["../bin/echidna", "sync.sol", "--reuse-build", "--config", s["config"], "--cluster-section", "../stray.json",
                                  "--disable-slither", "--format", "text", "--contract", "Sync", "--corpus-dir", "../stray-corpus"],
                                 cwd=os.path.join(s["dir"], "suite"), stdout=open(os.path.join(self.dir, "stray.log"), "w"), stderr=subprocess.STDOUT)
        try:
            self.eventually("the refusal", lambda: "the hub refused this shard: build differs" in open(os.path.join(self.dir, "stray.log")).read())
        finally:
            stray.kill()
            stray.wait()
        self.assertNotIn("stray", self.status(run)["shards"])

        # a note is shown and changes nothing
        ident = groups["A-01: alpha"].split()[0]
        n = self.control("--cluster-note", run, "--group", ident, "--note", "exempted on purpose, L-07", "--by", "somebody")
        self.assertEqual(n.returncode, 0, n.stderr)
        self.assertNotEqual(self.control("--cluster-note", run, "--group", "0" * 16, "--note", "x").returncode, 0)
        out, groups = self.groups(run)
        self.assertIn("note by somebody: exempted on purpose, L-07", groups["A-01: alpha"])
        self.assertRegex(out, r"\nbreaks: 4 \(1 changed, 1 not reproduced, 2 open\)\n")

        # and back
        r = self.sync(run, "--ref", self.first)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual((self.current(run)[0]["generation"], self.current(run)[0]["commit"]), (3, self.first))
        out, groups = self.groups(run)
        self.assertRegex(out, r"\nbreaks: 4 \(1 changed, 3 open\)\n")
        self.assertIn("note by somebody", groups["A-01: alpha"])
        self.assertIn("changed on", groups["C-02: gamma, renamed"])
        # the checkout itself never moved
        self.assertEqual((self.git("rev-parse", "HEAD"), self.git("status", "--porcelain")), (second, ""))

        x = self.control("--cluster-stop", run)
        self.assertEqual(x.returncode, 0, x.stdout + x.stderr)
        for h in ("one", "two"):
            self.assertEqual(self.claimed().count("release " + h), 1)
            self.assertNotIn(".echidna-cluster.lock", self.remains(h))
        self.assertIn("run is stopped", self.sync(run).stderr)
        self.assert_nothing_runs()

    def test_a_failed_sync_changes_nothing(self):
        for h in ("one", "two"):
            self.host(h)
        self.write_pool("one", "two")
        run = self.start()
        before = self.current(run)[0]
        self.pids_before = self.shard_pids(before)

        def refused(why, *args):
            r = self.sync(run, *args)
            self.assertNotEqual(r.returncode, 0, r.stdout)
            self.assertIn(why, r.stdout + r.stderr)
            self.assert_untouched(run, before)

        self.edit("sync.sol", ("version = 1", "version = 2"))
        refused("the checkout has uncommitted changes")
        self.commit("fine")
        refused("the checkout has no commit nonsense", "--ref", "nonsense")

        self.edit("sync.sol", ("calls += 3;", "calls += three;"))
        self.commit("does not compile")
        refused("Couldn't compile")
        self.git("revert", "--no-edit", "HEAD")

        self.edit("sync-2-b.yaml", ("Sync.beta(uint256)", "Sync.beta(uint8)"))
        self.commit("names a handler that is gone")
        refused("names handlers that the suite does not have: Sync.beta(uint8)")
        self.git("revert", "--no-edit", "HEAD")

        self.edit("sync.sol", ("  event AssertFail", "  constructor() { revert(\"no\"); }\n  event AssertFail"))
        self.commit("does not deploy")
        refused("the new build does not deploy")
        self.git("revert", "--no-edit", "HEAD")

        # one of two copies fails
        tar = os.path.join(self.hosts, "two/bin/tar")
        self.script(tar, "case $1 in -x*) cat > /dev/null; exit 1;; *) exec %s \"$@\";; esac" % shutil.which("tar"))
        refused("two: the copy failed")
        os.remove(tar)

        # a file more than before, and no host for it
        shutil.copy(os.path.join(self.suite, "sync-2-b.yaml"), os.path.join(self.suite, "sync-3-c.yaml"))
        self.commit("one more")
        refused("1 more config files than before, but only 0 free hosts")

    def test_a_shard_that_does_not_stop(self):
        for h in ("one", "two"):
            self.host(h)
        self.write_pool("one", "two")
        run = self.start()
        before = self.current(run)[0]
        self.pids_before = self.shard_pids(before)
        hub = open(os.path.join(self.runs, run, "pid")).read()
        stubborn = os.path.join(self.hosts, "two/bin/systemctl")
        self.script(stubborn, "case $1 in stop) exit 1;; *) exec %s \"$@\";; esac" % (shutil.which("systemctl") or "false"))
        self.edit("sync.sol", ("version = 1", "version = 2"))
        self.commit("fine")
        r = self.sync(run)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("two: cannot stop", r.stdout + r.stderr)
        # the other one is started again, in its own directory and on the old build
        after = self.shard_pids(before)
        self.assertEqual(len(set(after) & set(self.pids_before)), 1)
        self.pids_before = after
        self.eventually("both connected", lambda: all(s["connected"] for s in self.status(run)["shards"].values()))
        self.assert_untouched(run, before)
        self.assertEqual(open(os.path.join(self.runs, run, "pid")).read(), hub)
        os.remove(stubborn)

    def test_a_pinned_run_stays(self):
        for h in ("one", "two"):
            self.host(h)
        self.write_pool("one", "two")
        run = self.start("--cluster-pin")
        r = self.sync(run)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("the run is pinned", r.stderr)
        self.assertIn(", pinned", self.control("--cluster-status", run).stdout)

    def test_more_and_fewer_config_files(self):
        for h in ("one", "two", "three"):
            self.host(h)
        self.write_pool("one", "two", "three")
        run = self.start()
        self.edit("sync-1-a.yaml", (', "Sync.gamma(uint256)"', ""))
        shutil.copy(os.path.join(self.suite, "sync-2-b.yaml"), os.path.join(self.suite, "sync-3-c.yaml"))
        self.edit("sync-3-c.yaml", ("beta", "gamma"), ("corpus-2", "corpus-3"))
        self.commit("three files")
        r = self.sync(run)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        hosts = lambda: [(s["name"], s["host"]) for s in self.current(run)[0]["shards"]]
        self.assertEqual(hosts(), [("1-a", "one"), ("2-b", "two"), ("3-c", "three")])
        self.assertEqual(self.claimed(), ["claim one", "claim two", "claim three"])

        os.remove(os.path.join(self.suite, "sync-1-a.yaml"))
        os.remove(os.path.join(self.suite, "sync-2-b.yaml"))
        self.commit("one file")
        r = self.sync(run)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(hosts(), [("3-c", "three")])
        self.assertEqual(sorted(self.claimed()[3:]), ["release one", "release two"])
        self.assertNotIn(".echidna-cluster.lock", self.remains("one") + self.remains("two"))


if __name__ == "__main__":
    unittest.main(verbosity=2, warnings="ignore")
