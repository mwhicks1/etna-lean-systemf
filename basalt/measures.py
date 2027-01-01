r"""Input-quality measures of one sampled campaign, from Basalt's `measure` replays.

    measures(desc_path, ms_path, cov_path, tests_path, checkpoints) -> dict

`desc_path` is a `-describe` file of a replay under BASALT_DESCRIBE, so each line's message is
`<pass|fail|discard> <JSON array of the inputs' Lean reprs>`; the other three are a coverage replay's
BASALT_MEASURE_OUT, BASALT_COV_OUT and BASALT_MEASURE_OUT.tests. Every count is reported at each
checkpoint (a number of tests, discards included, in campaign order) and at the end.

Input measures (on the value, parsed from its repr into a tree of constructor labels):
  unique       distinct input tuples among the accepted tests
  size, depth  mean nodes and depth of an input tuple's trees, per accepted test
  kpath_k      distinct downward paths of exactly k labels, k = 1..3 (Havrikov & Zeller); a number
               is the label `#int`, so k = 1 is constructor coverage
  vpath_k      the same with a number of magnitude at most 64 labelled by its value
  qc2          distinct 2-way "eventually" descriptions (C, i, D): a D somewhere below C's i-th
               argument (QuickCover's t = 2 with the eventually operator)
Coverage measures (on the replay's SanitizerCoverage counters, the workload's code only):
  edges        edges hit; edges_acc by accepted tests
  traces       distinct traces (edges with libFuzzer hit-count buckets)
  rare_*       FairFuzz rarity: an edge is rare if hit by at most the smallest power of two >= the
               fewest tests hitting any edge; rare_edges, rare_acc_hits (accepted tests' hits on them)
  hill1/hill2  Hill numbers of the edges, abundance = distinct traces containing the edge (BeDivFuzz)
  gt           Good-Turing discovery probability f1 / n; jk1 = S + f1 (n - 1) / n (STADS), meaningful
               for random sampling only
Strings: Lean's `String` is a `List Char`, so a string literal is the node `#str` over the chain of
its characters (each the child of the one before), labelled by the character itself for printable
ASCII, `\xNN` for an ASCII control and `#U<category>` (Unicode general category) above ASCII. A
string thereby adds its length to `size`, its character n-grams to `kpath_k` (the 1..3-paths of the
chain) and the pairs (c, d), d somewhere after c, to `qc2`; its depth is counted as 1, not its
length, so `depth` stays the depth of the constructor tree. This is the one approximation of a
type's structure: every other value is the tree its `Repr` prints (applications, lists, tuples,
structures), with no per-type code, so a type whose `Repr` hides its structure (a custom instance)
is measured by what it prints.
The sets behind kpath_* and qc2 are returned under `sets`, so that a denominator (their union over
the strategies of a workload) can be taken afterwards.
"""
import json, math, re, unicodedata

TOKEN = re.compile(r'\s*(?:(#\[)|(:=)|([()\[\]{},])|("(?:[^"\\]|\\.)*")|(-?(?:0x[0-9a-fA-F]+|0b[01]+|\d+)(?:#\d+)?(?![\w.]))|([^\s()\[\]{},:"]+(?::[^\s()\[\]{},:="]+)*))')


def tokenize(s):
    out, i = [], 0
    while i < len(s):
        m = TOKEN.match(s, i)
        if not m or m.end() == i:
            if s[i:].strip() == "":
                break
            i += 1  # an unexpected character: skip it
            continue
        i = m.end()
        for k, g in enumerate(m.groups()):
            if g is not None:
                out.append((k, g))
                break
    return out


def label(ident):
    parts = ident.split(".")
    return ".".join(parts[-2:])


class Parser:
    """A Lean `Repr`'s output as (label, children): applications, lists, tuples, structures."""

    def __init__(self, toks):
        self.t, self.i = toks, 0

    def peek(self):
        return self.t[self.i] if self.i < len(self.t) else (None, None)

    def take(self):
        tok = self.peek()
        self.i += 1
        return tok

    def atom(self):
        k, g = self.peek()
        if k is None:
            return None
        if k == 2 and g in ")]},":
            return None
        if k == 1:
            return None
        self.take()
        if k == 4:
            v = int(g.split("#")[0], 0) if "x" in g or "b" in g else int(g.split("#")[0])
            return ("#int:" + (str(v) if abs(v) <= 64 else "big"), [])
        if k == 3:
            return ("#str", [], unquote(g))
        if k == 5:
            return (label(g), [])
        if k == 0 or g == "[":
            items = self.seq("]")
            return ("[]", items)
        if g == "(":
            items = self.seq(")")
            if len(items) == 1:
                return items[0]
            return ("(,)", items)
        if g == "{":
            fields, kids = [], []
            while self.peek()[1] not in ("}", None):
                k2, f = self.take()
                if self.peek()[0] == 1:
                    self.take()
                    fields.append(f)
                    kids.append(self.expr())
                if self.peek()[1] == ",":
                    self.take()
            self.take()
            return ("{" + ",".join(fields) + "}", kids)
        return None

    def seq(self, close):
        items = []
        while self.peek()[1] not in (close, None):
            e = self.expr()
            if e is not None:
                items.append(e)
            if self.peek()[1] == ",":
                self.take()
            elif self.peek()[1] != close:
                self.take()  # unparsed token: skip
        self.take()
        return items

    def expr(self):
        head = self.atom()
        if head is None:
            return None
        args = []
        while True:
            a = self.atom()
            if a is None:
                break
            args.append(a)
        if args:
            return (head[0], head[1] + args)
        return head


def parse(s):
    p = Parser(tokenize(s))
    e = p.expr()
    return e if e is not None else ("?", [])


ESC = {"n": "\n", "t": "\t", "r": "\r", "\\": "\\", '"': '"', "'": "'", "0": "\0"}


def unquote(g):
    """A Lean string literal's characters (its escapes `\\n`, `\\xHH`, `\\u{H..}`, ... decoded)."""
    out, i, b = [], 0, g[1:-1]
    while i < len(b):
        c = b[i]
        if c != "\\" or i + 1 == len(b):
            out.append(c); i += 1; continue
        e = b[i + 1]
        if e == "x" and i + 4 <= len(b):
            out.append(chr(int(b[i + 2:i + 4], 16))); i += 4
        elif e == "u" and i + 2 < len(b) and b[i + 2] == "{":
            j = b.index("}", i)
            out.append(chr(int(b[i + 3:j], 16))); i = j + 1
        else:
            out.append(ESC.get(e, e)); i += 2
    return "".join(out)


def char_label(c):
    o = ord(c)
    if o < 128:
        return "'" + c if 32 <= o < 127 else "'\\x%02x" % o
    return "#U" + unicodedata.category(c)


def chain_stats(parent, s, kp, kv, qc, qcs):
    """A string's characters as a chain below `#str` (whose parent is `parent`): adds the chain's
    paths, and (c, 0, d) for each d after c, the latter into qcs[c]; returns the labels below
    `#str`."""
    labs = [char_label(c) for c in s]
    if not labs:
        return set()
    up = [parent, "#str"] if parent else ["#str"]
    full = up + labs
    for k in (1, 2, 3):
        start = max(0, len(up) - k + 1)
        for j in range(start, len(full) - k + 1):
            t = tuple(full[j:j + k])
            kp[k].add(t[0] if k == 1 else t)
            kv[k].add(t[0] if k == 1 else t)
    first = {}
    for j, l in enumerate(labs):
        first.setdefault(l, j)
    at = {}
    for l, j in first.items():
        at.setdefault(j, []).append(l)
    suffix = set()
    for j in range(len(labs) - 1, -1, -1):
        if j in at:
            for l in at[j]:
                qcs.setdefault(l, set()).update(suffix)
        suffix.add(labs[j])
    return suffix


def bare(lab):
    return "#int" if lab.startswith("#int:") else lab


def tree_stats(t, kp, qc, kv, qcs, parent=None):
    """Nodes and depth of `t`; adds its 1..3-paths to kp[k] (numbers as `#int`) and kv[k] (small
    numbers by value), and its (C, i, D) to qc (a string's own pairs to qcs). Returns the set of
    labels in `t`."""
    vlab, kids = t[0], t[1]
    lab = bare(vlab)
    kp[1].add(lab)
    kv[1].add(vlab)
    if len(t) == 3:  # a string: the chain of its characters
        below = chain_stats(parent, t[2], kp, kv, qc, qcs)
        if below:
            qcs.setdefault("#str", set()).update(below)
        return 1 + len(t[2]), 1, below | {lab}
    size, depth, below = 1, 0, {lab}
    for i, c in enumerate(kids):
        kp[2].add((lab, bare(c[0])))
        kv[2].add((vlab, c[0]))
        for g in c[1]:
            kp[3].add((lab, bare(c[0]), bare(g[0])))
            kv[3].add((vlab, c[0], g[0]))
        s, d, b = tree_stats(c, kp, qc, kv, qcs, lab)
        size += s
        depth = max(depth, d)
        for x in b:
            qc.add((lab, i, x))
        below |= b
    return size, depth + 1, below


def hill(abund):
    n = sum(abund)
    if n == 0:
        return 0.0, 0.0
    ps = [a / n for a in abund if a]
    h = -sum(p * math.log(p) for p in ps)
    return math.exp(h), 1.0 / sum(p * p for p in ps)


def measures(desc_path, ms_path, cov_path, tests_path, checkpoints=(1000, 10000, 100000)):
    kp = {1: set(), 2: set(), 3: set()}
    kv = {1: set(), 2: set(), 3: set()}
    qc = set()
    qcs = {}
    seen = {}
    n = acc = disc = fail = 0
    size_sum = depth_sum = 0
    rows = []
    cps = sorted(checkpoints)

    def snap():
        rows.append({"tests": n, "accepted": acc, "discards": disc, "failures": fail,
                     "unique": len(seen),
                     "size": size_sum / acc if acc else None, "depth": depth_sum / acc if acc else None,
                     "kpath_1": len(kp[1]), "kpath_2": len(kp[2]), "kpath_3": len(kp[3]),
                     "vpath_1": len(kv[1]), "vpath_2": len(kv[2]), "vpath_3": len(kv[3]),
                     "qc2": len(qc) + sum(len(v) for v in qcs.values())})

    with open(desc_path) as f:
        for line in f:
            parts = line.rstrip("\n").split("\t")
            if len(parts) < 5:
                continue
            code, msg = parts[2], parts[4]
            n += 1
            tag, _, js = msg.partition(" ")
            if code == "2" or tag == "discard" or not js:
                disc += 1
            else:
                acc += 1
                if code == "1":
                    fail += 1
                st = seen.get(js)
                if st is None:
                    try:
                        inputs = json.loads(js)
                    except Exception:
                        inputs = []
                    sz = dp = 0
                    for r in inputs:
                        s, d, _ = tree_stats(parse(r), kp, qc, kv, qcs)
                        sz += s
                        dp = max(dp, d)
                    st = seen[js] = (sz, dp)
                size_sum += st[0]
                depth_sum += st[1]
            if cps and n == cps[0]:
                snap()
                cps.pop(0)
    if not rows or rows[-1]["tests"] != n:
        snap()

    # Coverage: the edges' first tests give edges over tests; the trace log gives traces over tests.
    first, hit = [], []
    with open(cov_path) as f:
        for line in f:
            o, t = line.split()
            if int(t):
                first.append(int(t))
                hit.append(o)
    first.sort()
    hashes = []
    with open(tests_path) as f:
        for line in f:
            h, d = line.split()
            hashes.append(h)
    distinct, curve = set(), {}
    want = {r["tests"] for r in rows}
    for i, h in enumerate(hashes, 1):
        distinct.add(h)
        if i in want:
            curve[i] = len(distinct)
    import bisect
    for r in rows:
        r["edges"] = bisect.bisect_right(first, r["tests"])
        r["traces"] = curve.get(r["tests"], len(distinct))

    hits, accs, trs = [], [], []
    with open(ms_path) as f:
        for line in f:
            _, h, a, t = line.split()
            hits.append(int(h)); accs.append(int(a)); trs.append(int(t))
    fin = rows[-1]
    fin["edges_acc"] = sum(1 for a in accs if a)
    if hits:
        lo = min(hits)
        cut = 1
        while cut < lo:
            cut *= 2
        rare = [i for i, h in enumerate(hits) if h <= cut]
        fin["rare_cutoff"] = cut
        fin["rare_edges"] = len(rare)
        fin["rare_acc_hits"] = sum(accs[i] for i in rare)
        fin["rare_trace_incidences"] = sum(trs[i] for i in rare)
    fin["hill1"], fin["hill2"] = hill(trs)
    ntests = len(hashes)
    f1 = sum(1 for h in hits if h == 1)
    f2 = sum(1 for h in hits if h == 2)
    fin["gt"] = f1 / ntests if ntests else None
    fin["jk1"] = len(hits) + f1 * (ntests - 1) / ntests if ntests else None
    fin["chao1"] = len(hits) + (f1 * f1 / (2 * f2) if f2 else f1 * (f1 - 1) / 2)
    return {"checkpoints": rows,
            "sets": {"kpath_1": sorted(map(str, kp[1])), "kpath_2": sorted(map(json.dumps, kp[2])),
                     "kpath_3": sorted(map(json.dumps, kp[3])),
                     "vpath_1": sorted(map(str, kv[1])), "vpath_2": sorted(map(json.dumps, kv[2])),
                     "vpath_3": sorted(map(json.dumps, kv[3])),
                     "qc2": sorted(map(json.dumps, qc)) +
                            sorted(json.dumps([c, 0, d]) for c, ds in qcs.items() for d in ds),
                     "edges": hit}}


if __name__ == "__main__":
    import sys
    r = measures(*sys.argv[1:5])
    r.pop("sets")
    print(json.dumps(r, indent=1))
