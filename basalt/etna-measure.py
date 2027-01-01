#!/usr/bin/env python3
"""ETNA sample step for a workload's `<generator><Mode>` strategies (`etna_basalt`'s, the Modes
module): etna-measure.py PROPERTY STRATEGY SEED TIMEOUT, run in the workload's `basalt/` directory.

Measures what a strategy generates, on the unmutated workload, instead of whether it finds a bug.
The strategy's campaign runs on `<generator>/<PROPERTY>` with every test logged (BASALT_SAMPLE_OUT),
stopped after ETNA_MEASURE_TESTS draws (default 100000, discards included) or ETNA_MEASURE_SECONDS
(default 600): `Plain` is Basalt's `record` backend in the uninstrumented `basalt_plain` (the same
distribution as its `io` backend), `Bytes` that executable's `bytes` backend, and the fuzz arms
`fuzz-run/basalt_fuzz` with `etna_basalt`'s flags. `record` counts accepted tests, so it runs with a
discard ratio of 1 and the log is cut to its first N draws, as libFuzzer's `-runs` counts them. The
log is replayed twice by `basalt_fuzz --backend=measure`: once for coverage (BASALT_COV_OUT,
BASALT_MEASURE_OUT), once under BASALT_DESCRIBE for the inputs. measures.py turns the three into
ETNA's one JSON line, status `passed`; ETNA_MEASURE_KEEP=<dir> keeps the files.

ETNA_MEASURE_PLAIN / ETNA_MEASURE_FUZZ name the executables."""
import json, os, shutil, subprocess, sys, tempfile, time

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.dont_write_bytecode = True
from measures import measures  # noqa: E402

# mode -> (executable, backend flags); "plain" is basalt_plain, "fuzz" basalt_fuzz. Longer suffixes
# first, so that a strategy splits into its generator and its mode at the right place.
ARMS = {
    "HybridCmp": ("fuzz", ["--backend=fuzz", "--hybrid", "--cmp"]),
    "FuzzCmp": ("fuzz", ["--backend=fuzz", "--cmp"]),
    "Hybrid": ("fuzz", ["--backend=fuzz", "--hybrid"]),
    "Random": ("fuzz", ["--backend=record", "-discard_ratio=1"]),
    "Plain": ("plain", ["--backend=record", "-discard_ratio=1"]),
    "Bytes": ("plain", ["--backend=bytes"]),
    "Fuzz": ("fuzz", ["--backend=fuzz"]),
}


def split(strategy):
    """`<generator><Mode>` as (generator, mode), or None."""
    for mode in ARMS:
        if strategy.endswith(mode) and len(strategy) > len(mode):
            return strategy[:-len(mode)], mode
    return None


def run(argv, env, timeout):
    try:
        p = subprocess.run(argv, capture_output=True, text=True, errors="replace", env=env, timeout=timeout)
        return p.stdout + p.stderr, p.returncode
    except subprocess.TimeoutExpired as e:
        dec = lambda b: b.decode(errors="replace") if isinstance(b, bytes) else (b or "")
        return dec(e.stdout) + dec(e.stderr), -9


def truncate(path, n):
    """Cut a sample log (Basalt's `encodeSample` records: 17-byte header, length at 13) to its first
    `n` records; returns (records, kept)."""
    data = open(path, "rb").read()
    off = count = 0
    cut = None
    while off + 17 <= len(data):
        ln = int.from_bytes(data[off + 13:off + 17], "little")
        if off + 17 + ln > len(data):
            break
        count += 1
        off += 17 + ln
        if count == n:
            cut = off
    if cut is not None and cut < len(data):
        open(path, "wb").write(data[:cut])
    return count, min(count, n)


def main():
    prop, strategy, seed = sys.argv[1], sys.argv[2], int(sys.argv[3])
    gm = split(strategy)
    rec = {"property": prop, "strategy": strategy, "seed": seed,
           "fuzz_mode": gm[1] if gm else None, "generator": gm[0] if gm else None}
    if gm is None:
        print(json.dumps(dict(rec, status="aborted", error=f"unknown strategy {strategy}"))); return 2
    gen, mode = gm
    ntests = int(os.environ.get("ETNA_MEASURE_TESTS", "100000"))
    budget = int(os.environ.get("ETNA_MEASURE_SECONDS", "600"))
    exes = {"plain": os.environ.get("ETNA_MEASURE_PLAIN", os.path.join(HERE, ".lake", "build", "bin", "basalt_plain")),
            "fuzz": os.environ.get("ETNA_MEASURE_FUZZ", os.path.join(HERE, "fuzz-run", "basalt_fuzz"))}
    target = f"{gen}/{prop}"
    work = tempfile.mkdtemp(prefix="etna-measure-", dir=os.environ.get("ETNA_FUZZ_TMP"))
    log = os.path.join(work, "samples.bin")
    which, flags = ARMS[mode]
    s = seed if seed else 2147483648
    argv = [exes[which], flags[0], target, *flags[1:], f"-seed={s}", f"-max_total_time={budget}",
            f"-runs={ntests}"]
    if which == "fuzz" and mode != "Random":
        argv += [f"-artifact_prefix={work}/", "-print_final_stats=0"]
    base_env = dict(os.environ)
    for k in ("BASALT_DESCRIBE", "BASALT_COV_OUT", "BASALT_MEASURE_OUT", "BASALT_SAMPLE_OUT"):
        base_env.pop(k, None)
    env = dict(base_env, BASALT_SAMPLE_OUT=log)
    t0 = time.monotonic()
    out, rc = run(argv, env, budget + 30)
    rec["campaign_s"] = round(time.monotonic() - t0, 3)
    rec["campaign_exit"] = rc
    gave_up = "gave up after" in out
    rec["gave_up"] = gave_up
    rec["found_bug"] = "*** BASALT PROPERTY FAILED ***" in out and not gave_up
    if not os.path.exists(log) or os.path.getsize(log) == 0:
        print(json.dumps(dict(rec, status="aborted", reason="empty sample log", tail=out[-2000:])))
        shutil.rmtree(work); return 0

    rec["logged"], rec["kept"] = truncate(log, ntests)
    cov, ms, desc = (os.path.join(work, n) for n in ("cov", "ms", "desc"))
    t1 = time.monotonic()
    out1, rc1 = run([exes["fuzz"], "--backend=measure", target, f"-log={log}"],
                    dict(base_env, BASALT_COV_OUT=cov, BASALT_MEASURE_OUT=ms), 3600)
    out2, rc2 = run([exes["fuzz"], "--backend=measure", target, f"-log={log}", f"-describe={desc}"],
                    dict(base_env, BASALT_DESCRIBE="1"), 3600)
    rec["replay_s"] = round(time.monotonic() - t1, 3)
    agree = [l for l in out1.splitlines() if l.startswith("[basalt] measure:")]
    rec["replay"] = agree[-1][len("[basalt] measure: "):] if agree else None
    try:
        m = measures(desc, ms, cov, ms + ".tests")
        rec.update(status="passed", measures=m["checkpoints"], sets=m["sets"])
    except Exception as e:  # a missing or malformed replay file
        rec.update(status="aborted", reason=f"measures: {e!r}", tail=(out + out1 + out2)[-3000:])
    keep = os.environ.get("ETNA_MEASURE_KEEP")
    if keep:
        dst = os.path.join(keep, f"{strategy}-{prop}-{seed}")
        shutil.rmtree(dst, ignore_errors=True)
        shutil.copytree(work, dst)
    shutil.rmtree(work)
    print(json.dumps(rec)); sys.stdout.flush()
    return 0


if __name__ == "__main__":
    sys.exit(main())
