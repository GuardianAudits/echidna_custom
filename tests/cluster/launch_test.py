#!/usr/bin/env python3
"""Tests of the launcher (--cluster-configs) with directories as hosts.

usage: launch_test.py ECHIDNA [unittest arguments]

Needs crytic-compile and solc. The shards run as real services of this machine
(systemd or tmux); every test stops what it started."""
import glob, http.server, json, os, shutil, signal, stat, subprocess, sys, tempfile, threading, time, unittest

HERE = os.path.dirname(os.path.abspath(__file__))
ECHIDNA = os.path.abspath(sys.argv.pop(1))
# nothing listens there; shards report that in their logs, but not the key
SECRET = "http://127.0.0.1:1/s3cret-rpc-key"
MEMORY = 32 * 1024 * 1024


class Node(http.server.BaseHTTPRequestHandler):
    """An empty chain."""
    block = {"number": "0x10", "hash": "0x" + "11" * 32, "parentHash": "0x" + "22" * 32, "timestamp": "0x65000000",
             "gasLimit": "0x1c9c380", "gasUsed": "0x0", "baseFeePerGas": "0x1", "miner": "0x" + "00" * 20,
             "difficulty": "0x0", "mixHash": "0x" + "33" * 32, "prevRandao": "0x" + "33" * 32, "transactions": []}
    answers = {"eth_chainId": "0x1", "eth_blockNumber": "0x10", "eth_getCode": "0x", "eth_getBalance": "0x0",
               "eth_getTransactionCount": "0x0", "eth_getStorageAt": "0x" + "00" * 32, "eth_getBlockByNumber": block}

    def do_POST(self):
        asked = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        body = json.dumps({"jsonrpc": "2.0", "id": asked["id"], "result": self.answers.get(asked["method"])}).encode()
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def log_message(self, *_):
        pass


class Hosts(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.mkdtemp(prefix="echidna-launch-")
        self.hosts = os.path.join(self.dir, "hosts")
        self.suite = os.path.join(self.dir, "suite")
        self.runs = os.path.join(self.dir, "runs")
        shutil.copytree(os.path.join(HERE, "suite"), self.suite)
        os.mkdir(self.hosts)
        self.ssh = os.path.join(self.hosts, "ssh")
        shutil.copy(os.path.join(HERE, "stand-in-ssh"), self.ssh)
        self.claims = os.path.join(self.dir, "claims.log")
        self.claim_cmd = os.path.join(self.dir, "claim")
        self.script(self.claim_cmd, 'echo "$1 $2" >> %s; ! [ "$1 $2" = "claim taken" ]' % self.claims)
        self.pool = os.path.join(self.dir, "pool.txt")

    def tearDown(self):
        for run in self.all_runs():
            # says so if it is stopped already
            self.control("--cluster-stop", run)
        shutil.rmtree(self.dir)

    def script(self, path, body):
        with open(path, "w") as f:
            f.write("#!/bin/sh\n" + body + "\n")
        os.chmod(path, 0o755)

    def host(self, name, load="0.10", free=MEMORY // 2, processes="", machine=None):
        base = os.path.join(self.hosts, name)
        os.makedirs(os.path.join(base, "home"))
        os.makedirs(os.path.join(base, "bin"))
        os.makedirs(os.path.join(base, "proc/sys/kernel/random"))
        for path, content in (("sys/kernel/random/boot_id", machine or "machine-" + name),
                              ("loadavg", load + " 0.1 0.1 1/1 1"),
                              ("meminfo", "MemTotal: %d kB\nMemAvailable: %d kB" % (MEMORY, free))):
            with open(os.path.join(base, "proc", path), "w") as f:
                f.write(content + "\n")
        self.script(os.path.join(base, "bin/ps"), "echo 1 sshd; echo 2 '%s'" % processes)
        return base

    def write_pool(self, *lines):
        with open(self.pool, "w") as f:
            f.write("# name columns\n" + "\n".join(lines) + "\n")

    def launch(self, *extra, file="relay.sol", contract="Relay", prefix="relay-", timeout=200):
        env = dict(os.environ, ECHIDNA_RPC_FALLBACK_URL=SECRET)
        return subprocess.run(
            [ECHIDNA, file, "--contract", contract, "--workers", "1", "--cluster-configs", prefix,
             "--cluster-pool", self.pool, "--cluster-ssh", self.ssh, "--cluster-dir", self.runs,
             "--cluster-claim-cmd", self.claim_cmd, *extra],
            cwd=self.suite, env=env, capture_output=True, text=True, timeout=timeout)

    def control(self, option, run, *args):
        return subprocess.run([ECHIDNA, option, run, "--cluster-dir", self.runs, *args],
                              capture_output=True, text=True, timeout=200)

    def all_runs(self):
        return [r for r in (os.listdir(self.runs) if os.path.isdir(self.runs) else [])
                if os.path.exists(os.path.join(self.runs, r, "run.json"))]

    def manifest(self):
        [run] = self.all_runs()
        with open(os.path.join(self.runs, run, "run.json")) as f:
            return json.load(f)

    def hub(self, run):
        with open(os.path.join(self.runs, run, "hub/status.json")) as f:
            return json.load(f)

    def claimed(self):
        if not os.path.exists(self.claims):
            return []
        return open(self.claims).read().split("\n")[:-1]

    def remains(self, name):
        """What a host still has: runs, and the lock."""
        home = os.path.join(self.hosts, name, "home")
        return sorted(os.listdir(home))

    def eventually(self, what, condition, seconds=60):
        end = time.time() + seconds
        while time.time() < end:
            try:
                if condition():
                    return
            except (OSError, ValueError, KeyError):
                pass
            time.sleep(0.5)
        self.fail("did not happen: " + what)

    def assert_nothing_runs(self):
        out = subprocess.run(["ps", "-eo", "args"], capture_output=True, text=True).stdout
        self.assertEqual([l for l in out.split("\n") if self.dir in l], [])


class Cluster(Hosts):
    # --- choosing hosts

    def test_chooses_the_first_good_hosts(self):
        self.host("busy1", processes="echidna")
        self.host("good1")
        self.host("loaded", load=str(os.cpu_count()))
        self.host("small", free=MEMORY // 4)
        self.host("strange")
        open(os.path.join(self.hosts, "strange", "unknown-key"), "w").close()
        self.host("alias", machine="machine-good1")
        self.host("itself", machine=open("/proc/sys/kernel/random/boot_id").read().strip())
        locked = self.host("locked")
        os.mkdir(os.path.join(locked, "home/.echidna-cluster.lock"))
        with open(os.path.join(locked, "home/.echidna-cluster.lock/run"), "w") as f:
            f.write("other-run\n")
        for h in ("good2", "good3", "good4"):
            self.host(h)
        self.write_pool("busy1", "good1 workers=2", "loaded", "small", "strange", "alias", "itself", "locked",
                        "nowhere", "good2 mem=4G # a comment", "good3", "good4")
        r = self.launch("--cluster-dry-run")
        self.assertEqual(r.returncode, 0, r.stderr)
        for line in ("relay-1-first.yaml -> good1", "relay-2-second.yaml -> good2", "relay-3-fire.yaml -> good3",
                     "busy1: rejected, busy: runs echidna", "loaded: rejected, busy: load",
                     "small: rejected, only 8.0 of 32.0 GB", "strange: rejected, ssh not usable: Host key verification failed.",
                     "alias: rejected, the same machine as good1", "itself: rejected, it is this host",
                     "locked: rejected, locked by run other-run",
                     "nowhere: rejected, ssh not usable: ssh: Could not resolve"):
            self.assertIn("cluster: " + line, r.stdout)
        self.assertNotIn("-> good4", r.stdout)
        self.assertEqual(self.claimed(), [])
        self.assertEqual(self.remains("good1"), [])
        self.assertFalse(os.path.exists(self.runs))
        # whatever the user's configuration says
        with open(os.path.join(self.hosts, "ssh.log")) as f:
            for call in map(json.loads, f):
                self.assertIn("StrictHostKeyChecking=yes", call)
                self.assertIn("UpdateHostKeys=no", call)

    def test_too_few_hosts_start_nothing(self):
        for h in ("one", "two"):
            self.host(h)
        self.host("three", processes="medusa")
        self.write_pool("one", "two", "three")
        r = self.launch()
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("3 config files need 3 hosts, but only 2 of 3 can be used. Nothing was started.", r.stderr)
        self.assertEqual(self.claimed(), [])
        self.assertEqual(self.remains("one") + self.remains("two"), [])

    def test_bad_input_is_refused(self):
        self.host("one")
        for pool, extra, message in (("-oProxyCommand=x", [], "invalid host name"),
                                     ("one\none", [], "in the pool twice"),
                                     ("one color=red", [], "invalid column"),
                                     ("one dir=/a/../b", [], "invalid column"),
                                     ("one", ["--config", "relay-1-first.yaml"], "exclude each other")):
            self.write_pool(pool)
            r = self.launch(*extra)
            self.assertNotEqual(r.returncode, 0)
            self.assertIn(message, r.stderr)
        r = self.launch(prefix="nothing-")
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("no YAML file starts with nothing-", r.stderr)
        r = self.control("--cluster-stop", "../x")
        self.assertIn("invalid run name", r.stderr)

    # --- failures on the way

    def check_released(self, r, hosts):
        self.assertNotEqual(r.returncode, 0)
        for h in hosts:
            self.assertEqual(self.claimed().count("claim " + h), 1)
            self.assertEqual(self.claimed().count("release " + h), 1)
            self.assertNotIn(".echidna-cluster.lock", self.remains(h))
        self.assert_nothing_runs()

    def test_a_host_that_cannot_be_claimed_is_skipped(self):
        # the last host fails to unpack, so nothing gets started
        for h in ("one", "taken", "two", "broken"):
            self.host(h)
        self.script(os.path.join(self.hosts, "broken/bin/tar"), "echo 'tar: disk full' >&2; exit 1")
        self.write_pool("one", "taken", "two", "broken")
        r = self.launch()
        self.assertIn("taken: cannot be claimed", r.stdout)
        self.assertIn("broken: the copy failed: tar: disk full", r.stderr)
        self.check_released(r, ("one", "two", "broken"))
        self.assertNotIn("release taken", self.claimed())

    def test_a_damaged_copy_is_noticed(self):
        for h in ("one", "two", "three"):
            self.host(h)
        # changes one byte of the contract after unpacking
        self.script(os.path.join(self.hosts, "two/bin/tar"),
                    '/usr/bin/tar "$@" && case "$*" in *-xzf*) printf X >> suite/relay.sol;; esac')
        self.write_pool("one", "two", "three")
        r = self.launch()
        self.assertIn("two: the copy failed", r.stderr)
        self.assertIn("the copied files differ", r.stderr)
        self.check_released(r, ("one", "two", "three"))

    def test_a_failed_start_stops_the_others(self):
        for h in ("one", "two", "three"):
            self.host(h)
        for command in ("systemd-run", "tmux", "setsid"):
            self.script(os.path.join(self.hosts, "three/bin", command), "echo 'no start here' >&2; exit 1")
        self.write_pool("one", "two", "three")
        r = self.launch()
        self.assertIn("three: cannot start the shard: no start here", r.stderr)
        self.check_released(r, ("one", "two", "three"))

    def start_and_wait_for_the_copy(self):
        """A start that hangs while it copies the suite, with all hosts claimed."""
        for h in ("one", "two", "three"):
            self.host(h)
            self.script(os.path.join(self.hosts, h, "bin/tar"), "sleep 30; exit 1")
        self.write_pool("one", "two", "three")
        launcher = subprocess.Popen(
            [ECHIDNA, "relay.sol", "--contract", "Relay", "--workers", "1", "--cluster-configs", "relay-",
             "--cluster-pool", self.pool, "--cluster-ssh", self.ssh, "--cluster-dir", self.runs,
             "--cluster-claim-cmd", self.claim_cmd],
            cwd=self.suite, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
        self.eventually("the copy", lambda: "copying to 3 hosts" in launcher.stdout.readline())
        for h in ("one", "two", "three"):
            self.assertIn(".echidna-cluster.lock", self.remains(h))
        return launcher

    def assert_released_once(self):
        for h in ("one", "two", "three"):
            self.assertEqual(self.claimed().count("release " + h), 1)
            self.assertNotIn(".echidna-cluster.lock", self.remains(h))

    def test_a_start_that_is_cut_off_releases_its_hosts(self):
        for sig in (signal.SIGHUP, signal.SIGTERM):
            with self.subTest(sig):
                launcher = self.start_and_wait_for_the_copy()
                # nobody reads what it says any more, as after closing the terminal
                launcher.stdout.close()
                launcher.stderr.close()
                launcher.send_signal(sig)
                self.assertNotEqual(launcher.wait(60), 0)
                self.assert_released_once()
            shutil.rmtree(self.hosts + "/one"), shutil.rmtree(self.hosts + "/two"), shutil.rmtree(self.hosts + "/three")
            os.remove(self.claims)

    def test_a_killed_start_is_cleaned_up_by_a_stop(self):
        launcher = self.start_and_wait_for_the_copy()
        launcher.kill()
        launcher.communicate()
        [run] = os.listdir(self.runs)
        r = self.control("--cluster-stop", run)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("never started, releasing its hosts", r.stdout)
        self.assert_released_once()
        # somebody else may have the hosts by now
        self.assertNotEqual(self.control("--cluster-stop", run).returncode, 0)
        self.assert_released_once()

    def test_a_shard_with_another_state_is_missing(self):
        for h in ("one", "two", "three"):
            self.host(h)
        with open(os.path.join(self.suite, "relay-2-second.yaml"), "a") as f:
            f.write("balanceAddr: 12345\n")
        # the state of the first shard to connect counts, so this one comes later
        self.script(os.path.join(self.hosts, "two", "bin/systemd-run"), 'sleep 8; exec /usr/bin/systemd-run "$@"')
        self.write_pool("one", "two", "three")
        r = self.launch("--cluster-start-timeout", "25")
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("1 of 3 shards are missing. The others keep running", r.stderr)
        self.assertIn("initial state differs", r.stderr)
        [run] = self.all_runs()
        shards = self.hub(run)["shards"]
        self.assertEqual(sorted(n for n in shards if shards[n]["connected"]), ["1-first", "3-fire"])

    # --- a whole run

    def test_isolated(self):
        for h in ("one", "two", "three"):
            self.host(h)
        self.write_pool("one", "two", "three")
        r = self.launch("--cluster-isolated")
        self.assertEqual(r.returncode, 0, r.stderr)
        run = self.manifest()["run"]
        self.assertFalse(os.path.exists(os.path.join(self.runs, run, "hub")))
        self.assertNotIn('"-R"', open(os.path.join(self.hosts, "ssh.log")).read())
        s = self.control("--cluster-status", run)
        self.assertEqual(s.returncode, 0, s.stdout)
        self.assertEqual(s.stdout.count("running"), 3)
        for shard in self.manifest()["shards"]:
            self.assertNotIn("hub: ", open(os.path.join(shard["dir"], "log")).read())
        self.assertEqual(self.control("--cluster-stop", run).returncode, 0)
        self.assert_nothing_runs()

    def test_breaks_of_isolated_shards_are_merged(self):
        for n in (1, 2):
            self.host("h%d" % n)
            with open(os.path.join(self.suite, "solo-%d.yaml" % n), "w") as f:
                f.write("testMode: assertion\ntestLimit: 1000000000\nseed: %d\nfilterBlacklist: false\n" % n +
                        'filterFunctions: ["Relay.loud(uint256)"]\ncluster:\n  statsInterval: 1\n')
        self.write_pool("h1", "h2")
        r = self.launch("--cluster-isolated", prefix="solo-")
        self.assertEqual(r.returncode, 0, r.stderr)
        run = self.manifest()["run"]
        time.sleep(5)
        s = self.control("--cluster-status", run)
        # both found both, that makes two breaks and not four
        self.assertIn("\nbreaks: 2\n", s.stdout)
        self.assertRegex(s.stdout, r"loud\(uint256\): R-01: four  \(\d+ hits on 1 2, ")
        x = self.control("--cluster-stop", run)
        self.assertEqual(x.returncode, 0, x.stderr)
        self.assertIn("\nbreaks: 2\n", x.stdout)
        with open(os.path.join(self.runs, run, "summary.json")) as f:
            summary = json.load(f)
        self.assertEqual(sorted((g["reason"], g["reports"], g["found_by"]) for g in summary["breaks"]),
                         [("R-01: four", 2, ["1", "2"]), ("R-02: two", 2, ["1", "2"])])
        for name in ("1", "2"):
            files = glob.glob(os.path.join(self.runs, run, "results", name, "state/breaks/reproducers/*.txt"))
            self.assertEqual(len(files), 2)
        # a status after the end reads the collected files
        self.assertIn("\nbreaks: 2\n", self.control("--cluster-status", run).stdout)

    def test_whole_run(self):
        for h in ("one", "two", "three", "four", "five"):
            self.host(h)
        with open(os.path.join(self.suite, ".env"), "w") as f:
            f.write("KEY=" + SECRET + "\n")
        self.write_pool("one", "two workers=2 rts=-M2G,-A16m arenas=2", "three", "four", "five")
        # somebody else's Echidna
        other = os.path.join(self.dir, "other")
        os.mkdir(other)
        shutil.copy(os.path.join(self.suite, "relay.sol"), other)
        stranger = subprocess.Popen([ECHIDNA, "relay.sol", "--format", "text", "--test-limit", "1000000000", "--workers", "1",
                                     "--test-mode", "assertion", "--disable-slither", "--contract", "Relay"], cwd=other,
                                    stdout=open(os.path.join(other, "log"), "w"), stderr=subprocess.DEVNULL)
        self.addCleanup(lambda: (stranger.terminate(), stranger.wait()))

        # the first URL works, the one from the environment does not
        node = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Node)
        threading.Thread(target=node.serve_forever, daemon=True).start()
        self.addCleanup(lambda: (node.shutdown(), node.server_close()))
        url = "http://127.0.0.1:%d/s3cret-from-the-command-line" % node.server_port
        r = self.launch("--rpc-url", url, "--rpc-block", "16", "--cluster-rts", "-M3G", "--coverage-formats", "lcov")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        manifest = self.manifest()
        run, home = manifest["run"], os.path.join(self.runs, manifest["run"])
        self.assertEqual([(s["config"], s["host"]) for s in manifest["shards"]],
                         [("relay-1-first.yaml", "one"), ("relay-2-second.yaml", "two"), ("relay-3-fire.yaml", "three")])
        self.assertEqual(self.remains("four") + self.remains("five"), [])
        token = open(os.path.join(home, "token")).read().strip()

        # the bug needs a call of each shard, in order
        self.eventually("the break", lambda: self.hub(run)["breaks"], 120)
        [group] = self.hub(run)["breaks"]
        self.assertEqual((group["handler"], group["reason"]), ("fire()", "R-03: fired"))
        self.assertEqual(self.hub(run)["import_mismatches"], 0)

        # no secret where others can read it
        processes = subprocess.run(["ps", "-eo", "args"], capture_output=True, text=True).stdout
        # the launcher's own command line had the URL, but it is gone by now
        for text in (processes, r.stdout, r.stderr, open(os.path.join(home, "run.json")).read(),
                     open(os.path.join(home, "log")).read(), open(os.path.join(self.hosts, "ssh.log")).read(),
                     *(open(os.path.join(s["dir"], "log")).read() for s in manifest["shards"])):
            self.assertNotIn("s3cret", text)
            self.assertNotIn(token, text)
        for s in manifest["shards"]:
            self.assertEqual(stat.S_IMODE(os.stat(s["dir"]).st_mode), 0o700)
            for secret in ("token", "env"):
                self.assertEqual(stat.S_IMODE(os.stat(os.path.join(s["dir"], secret)).st_mode), 0o600)
            self.assertIn(url, open(os.path.join(s["dir"], "env")).read())
            self.assertEqual("MALLOC_ARENA_MAX=2" in open(os.path.join(s["dir"], "env")).read(), s["host"] == "two")
            self.assertFalse(os.path.exists(os.path.join(s["dir"], "suite/.env")))
        commands = [open(os.path.join(s["dir"], "run.sh")).read().replace("'", "") for s in manifest["shards"]]
        self.assertIn("--workers 2", commands[1])
        self.assertIn("+RTS -M2G -A16m -RTS", commands[1])
        self.assertIn("+RTS -M3G -RTS", commands[0])
        self.assertIn("--coverage-formats lcov", commands[0])

        # calls/s needs two lines in the shard's log
        self.eventually("calls/s", lambda: " - " not in self.control("--cluster-status", run).stdout, 60)
        s = self.control("--cluster-status", run)
        self.assertEqual(s.returncode, 0, s.stdout)
        self.assertRegex(s.stdout, r"three +relay-3-fire.yaml +running +(?:evm2 +)?\d+ +\d+ +\d+ +\d+ +0 +1 +\d+ s ago")

        # the hub dies and comes back
        def pids(of):
            out = subprocess.run(["ps", "-eo", "pid,args"], capture_output=True, text=True).stdout
            # a static build runs as it is, another one through the loader in its bundle
            return [int(l.split()[0]) for l in out.split("\n") if of in l and os.path.basename(l.split()[1]) == "echidna"]
        before = self.hub(run)
        [hub] = pids("--cluster-serve " + home)
        os.kill(hub, signal.SIGKILL)
        self.eventually("another hub", lambda: pids("--cluster-serve " + home) not in ([], [hub]))
        def all_back():
            now = self.hub(run)
            return now["hub"] == before["hub"] and all(x["connected"] and x["seconds_since_contact"] < 5 for x in now["shards"].values())
        self.eventually("all shards back", all_back, 90)
        self.assertGreaterEqual(self.hub(run)["sequences"], before["sequences"])

        # one shard dies, the others go on
        # the command line of a shard has relative paths only
        [victim] = [p for p in pids("--cluster-section")
                    if os.readlink("/proc/%d/cwd" % p).startswith(manifest["shards"][1]["dir"] + "/")]
        os.kill(victim, signal.SIGKILL)
        self.eventually("noticed", lambda: "ended with code 137" in self.control("--cluster-status", run).stdout)
        self.assertNotEqual(self.control("--cluster-status", run).returncode, 0)
        self.assertEqual(self.control("--cluster-status", run).stdout.count(" running "), 2)

        def fuzzing():
            return open(os.path.join(other, "log")).read().count("[status]")
        self.assertIsNone(stranger.poll())
        x = self.control("--cluster-stop", run)
        self.assertEqual(x.returncode, 0, x.stdout + x.stderr)
        then = fuzzing()
        self.assertGreater(then, 0)
        for s in manifest["shards"]:
            results = os.path.join(home, "results", s["name"])
            self.assertTrue(os.path.exists(os.path.join(results, "log")))
            self.assertFalse(os.path.exists(os.path.join(s["dir"], "token")) or os.path.exists(os.path.join(s["dir"], "env")))
            self.assertEqual(self.claimed().count("release " + s["host"]), 1)
            self.assertNotIn(".echidna-cluster.lock", self.remains(s["host"]))
        # an interrupted shard saves its corpus and coverage, a killed one cannot
        for name, n in (("1-first", 1), ("3-fire", 3)):
            results = os.path.join(home, "results", name, "suite", "corpus-%d" % n)
            self.assertTrue(glob.glob(results + "/coverage/*.txt"), name)
            self.assertTrue(glob.glob(results + "/covered.*.lcov"), name)
            self.assertEqual(glob.glob(results + "/covered.*.txt"), [])
        self.assertTrue(glob.glob(os.path.join(home, "results/3-fire/suite/corpus-3/reproducers/*.txt")))
        self.assertIsNone(stranger.poll(), "the stop reached an unrelated process")
        self.eventually("the unrelated process goes on", lambda: fuzzing() > then, 30)
        # the user's own suite is as it was
        self.assertEqual(sorted(os.listdir(self.suite)), sorted([".env"] + os.listdir(os.path.join(HERE, "suite"))))
        self.assertEqual(self.control("--cluster-stop", run).returncode, 0)


if __name__ == "__main__":
    unittest.main(verbosity=2, warnings="ignore")
