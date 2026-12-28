"""Makes state.json, build.json and runs.txt from a recording of forge.

1. forge at the commit in foundry-core/UPSTREAM, with recorder.patch
2. in this folder: FUZZ_RECORD=recording.jsonl FUZZ_RECORD_ONLY=state,worker,run,call
     forge test --threads 1 --invariant-workers 1 --fuzz-seed 0x1
3. python3 fixture.py recording.jsonl
"""
import hashlib, json, sys

number = lambda text: int(text or "0x0", 16)
state = worker = None
runs = []
for line in open(sys.argv[1]):
    event = json.loads(line)
    kind = event["e"]
    if kind == "state":
        state = event
    elif kind == "worker":
        worker = event
    elif kind == "run":
        runs.append(hashlib.sha256())
    elif kind == "call":
        tx = event["tx"]
        call = [number(tx.get("warp")), number(tx.get("roll")), tx["sender"], tx["calldata"], number(tx.get("value"))]
        runs[-1].update((" ".join(map(str, call)) + "\n").encode())

accounts = {
    a["address"]: {"nonce": a["nonce"] or 0, "balance": a["balance"] or "0x0", "code": a["code"] or "0x", "storage": dict(a["slots"])}
    for a in state["accounts"]
}
targets = [{name: target[name] for name in ("address", "name", "abi", "only", "never")} for target in worker["targets"]]
build = {
    "targets": targets,
    "senders": worker["senders"],
    "excluded_senders": worker["excluded_senders"],
    "libraries": state["libraries"],
    "words": state["words"],
    "strings": state["strings"],
    "bytes": state["bytes"],
    # The recorder does not write how many values an enum has.
    "enums": {"Shop.Kind": 3},
}
json.dump(accounts, open("state.json", "w"), indent=1)
json.dump(build, open("build.json", "w"), indent=1)
open("runs.txt", "w").write("".join(run.hexdigest()[:16] + "\n" for run in runs))
