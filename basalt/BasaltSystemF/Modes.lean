import EtnaLean.Runner
/-!
# Basalt's backends as Etna strategies

A strategy `<generator><Mode>` runs the workload's Basalt generator `<generator>` (a strategy of its
own, run in-process by `etna_basalt`) under one of Basalt's backends (Basalt's
`fuzz-run/README.md`), as the property `<generator>/<property>` of one of two executables:

- `Plain`: `basalt_plain --backend=io`, uninstrumented random testing, the fair baseline;
- `Bytes`: `basalt_plain --backend=bytes`, `FuzzGen` on random bytes, without feedback;
- `Random`: `basalt_fuzz --backend=io-cov`, random testing in the fuzz executable, with coverage
  counted as the fuzzing backend counts it, so that its speed is comparable to the others';
- `Fuzz`: `basalt_fuzz --backend=fuzz`, coverage-guided fuzzing with libFuzzer;
- `FuzzCmp`: `--backend=fuzz --cmp`, fuzzing that plants values from the code's comparisons;
- `Hybrid`: `--backend=fuzz --hybrid`, random and fuzzing rounds in turn;
- `HybridCmp`: `--backend=fuzz --hybrid --cmp`.

`--seed N` becomes `-seed=N`, except `0`, which libFuzzer and Basalt read as "pick a random seed":
it becomes `-seed=2147483648`, outside the seeds Etna gives (below 2^31). There is no test budget by
default: a trial runs until it finds the bug or the experiment's `timeout` stops it
(`-runs=2147483647`, libFuzzer's largest); `--attempts N`, for runs by hand, passes `-runs=N`.

The result is read from the executable's exit code and output: `0` is a pass; `77` with Basalt's
failure report is a failure (or, with "gave up", too many discards); any other end, such as a crash
or libFuzzer's time or memory limit, is `Aborted`. `size` is `null`, `gen_errors` 0, and `discards`
`null` when the output does not give it (a fuzzing campaign that passed). The counterexample is the
first line of Basalt's `counterexample` field, the JSON array of the inputs' `repr`s.
-/

namespace EtnaBasalt

/-- A mode: the strategy-name suffix, whether it runs in `basalt_plain` (else `basalt_fuzz`), the
backend flag, and the Basalt flags that follow the property name. -/
structure Mode where
  suffix : String
  plain : Bool
  backend : String
  flags : List String

def modes : List Mode :=
  [⟨"Plain", true, "--backend=io", []⟩,
   ⟨"Bytes", true, "--backend=bytes", []⟩,
   ⟨"Random", false, "--backend=io-cov", []⟩,
   ⟨"Fuzz", false, "--backend=fuzz", []⟩,
   ⟨"FuzzCmp", false, "--backend=fuzz", ["--cmp"]⟩,
   ⟨"Hybrid", false, "--backend=fuzz", ["--hybrid"]⟩,
   ⟨"HybridCmp", false, "--backend=fuzz", ["--hybrid", "--cmp"]⟩]

/-- The strategy `s` as a generator (one of `gens`) and a mode, if it is one. -/
def parse (gens : List String) (s : String) : Option (String × Mode) :=
  gens.findSome? fun g => (modes.find? (g ++ ·.suffix == s)).map (g, ·)

/-- libFuzzer's largest `-runs` (a C `int`): no trial reaches it before a timeout. -/
def noBudget : Nat := 2147483647

/-- This package's directory, from this executable's path (`<package>/.lake/build/bin/…`), so
that the runner works from any directory. -/
def packageDir : IO System.FilePath := do
  let some pkg := (← IO.appPath).parent >>= (·.parent) >>= (·.parent) >>= (·.parent)
    | throw (IO.userError "cannot find the package from this executable's path")
  return pkg

def contains (s part : String) : Bool := (s.splitOn part).length > 1

/-- The text after `label` (padded with spaces, then `:`) on the first line that starts with it. -/
def field (out label : String) : Option String :=
  (out.splitOn "\n").findSome? fun l =>
    if l.startsWith label then
      let rest := (l.drop label.length).trimAsciiStart
      if rest.startsWith ":" then some (rest.drop 1).trimAsciiStart.toString else none
    else none

/-- The leading number of `s`. -/
def leadingNat (s : String) : Option Nat :=
  (s.takeWhile Char.isDigit).toString.toNat?

/-- The number before `" discarded"` in `s`, as in `84 (3 discarded)`. -/
def discardsIn (s : String) : Option Nat :=
  match s.splitOn " discarded" with
  | before :: _ :: _ => ((before.splitOn "(").getLast!).toNat?
  | _ => none

/-- How many tests a passing campaign ran: `[basalt] <label>: N runs, no counterexample (D
discarded)` from a random backend, or `[basalt] runs N, …` from a fuzzing campaign. -/
def passCounts (out : String) : Option Nat × Option Nat :=
  let lines := out.splitOn "\n"
  let tag := " runs, no counterexample"
  match lines.find? (fun l => l.startsWith "[basalt]" && contains l tag) with
  | some l => (((l.splitOn tag).head!.splitOn " ").getLast!.toNat?, discardsIn l)
  | none =>
    match lines.find? (·.startsWith "[basalt] runs ") with
    | some l => (leadingNat (l.drop "[basalt] runs ".length).toString, none)
    | none => (none, none)

def optNat : Option Nat → String
  | some n => toString n
  | none => "null"

structure Result where
  status : String
  tests : Option Nat
  discards : Option Nat
  counterexample : Option String

/-- A campaign's result from its exit code and its output (stdout and stderr together). -/
def readResult (code : UInt32) (out : String) : Result :=
  let failed := contains out "*** BASALT PROPERTY FAILED ***"
  let runs := field out "runs"
  let tests := runs >>= leadingNat
  let discards := runs >>= discardsIn
  match code, failed, field out "counterexample" with
  | 0, _, _ => let (t, d) := passCounts out; ⟨"Passed", t, d, none⟩
  | 77, true, some c =>
    if c.startsWith "none" then ⟨"GaveUp", tests, discards, none⟩
    else ⟨"FoundBug", tests, discards, some c⟩
  | _, _, _ => ⟨"Aborted", tests, discards, none⟩

/-- Run strategy `s` (generator `gen`, mode `m`) on the properties `sel` of variant `v`, printing
one JSON line each. -/
def run (s gen : String) (m : Mode) (v : String) (sel : List String) (rest : List String) :
    IO UInt32 := do
  let pkg ← packageDir
  let exe := if m.plain then pkg / ".lake" / "build" / "bin" / "basalt_plain"
    else pkg / "fuzz-run" / "basalt_fuzz"
  unless ← exe.pathExists do
    IO.eprintln s!"{exe} is missing: build it (steps.json's build steps)"; return 2
  let seed := Etna.flag rest "--seed" 0
  let attempts? := if rest.contains "--attempts" then some (Etna.flag rest "--attempts" 0) else none
  for name in sel do
    -- libFuzzer writes a failing input to a file: it goes to a folder of its own, removed after
    let dir ← IO.FS.createTempDir
    let argv := #[m.backend, s!"{gen}/{name}"] ++ m.flags.toArray ++
      #[s!"-seed={if seed == 0 then 2147483648 else seed}", s!"-runs={attempts?.getD noBudget}",
        s!"-artifact_prefix={dir}/"]
    let t0 ← IO.monoNanosNow
    let o ← IO.Process.output { cmd := exe.toString, args := argv }
    let t1 ← IO.monoNanosNow
    IO.FS.removeDirAll dir
    if o.exitCode == 2 then
      IO.eprintln s!"usage error from {exe}:\n{o.stderr}"; return 2
    let r := readResult o.exitCode (o.stdout ++ "\n" ++ o.stderr)
    let secs := (Float.ofNat (t1 - t0)) / 1e9
    IO.println <| "{" ++ ", ".intercalate [
      s!"\"variant\": {Etna.jsonStr v}", s!"\"property\": {Etna.jsonStr name}",
      s!"\"strategy\": {Etna.jsonStr s}", s!"\"seed\": {seed}", "\"size\": null",
      s!"\"attempts\": {optNat attempts?}", s!"\"tests\": {optNat r.tests}",
      s!"\"discards\": {optNat r.discards}", "\"gen_errors\": 0",
      s!"\"status\": {Etna.jsonStr r.status}", s!"\"foundbug\": {r.status == "FoundBug"}",
      s!"\"time_s\": {secs}", s!"\"counterexample\": {r.counterexample.getD "null"}"] ++ "}"
  return 0

end EtnaBasalt
