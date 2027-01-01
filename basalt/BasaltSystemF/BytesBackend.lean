import Basalt.Fuzz.Basic
import Basalt.Fuzz.SampleLog
import Basalt.PBT.Driver

/-!
# `--backend=bytes`: `FuzzGen` on random bytes, without feedback

The control arm for the fuzzing backends' input distribution. Each test decodes a fresh byte string
through `FuzzGen`, the decoder libFuzzer's inputs go through: uniform bytes, of a log-uniform length
up to `-max_len` (default 1024). There is no coverage feedback and no mutation, so a bug this arm
finds as fast as `fuzz` does is found by the decoder's distribution (a short input reads zeros past
its end, so small choices), not by guidance.
-/

namespace BytesCtl

open Basalt.PBT Basalt.Fuzz

/-- The longest input a test draws: `-max_len`, or 1024. -/
def maxLen (argv : Array String) : Nat :=
  ((flagValue? argv "-max_len=").bind String.toNat?).getD 1024

/-- A length in `[0, m]`, log-uniform: `2^u - 1`, for `u` uniform over `[0, log2 (m + 1)]` in
sixteenths. -/
def drawLen (m : Nat) : IO Nat := do
  let u ← IO.rand 0 (Nat.log2 (m + 1) * 16)
  let n := (2 : Float) ^ (u.toFloat / 16) - 1
  pure (min m n.toUInt64.toNat)

def drawBytes (n : Nat) : IO ByteArray := do
  let mut b := ByteArray.emptyWithCapacity n
  for _ in [0:n] do
    b := b.push (← IO.rand 0 255).toUInt8
  pure b

def backend : Backend where
  name := "bytes"
  campaign T argv := do
    if let some n := (flagValue? argv "-seed=").bind String.toNat? then IO.setRandSeed n
    let m := maxLen argv
    let step : IO TestOutcome := do
      let bytes ← drawBytes (← drawLen m)
      let r := runOne (T FuzzGen) bytes
      -- logged as read, for the measurement runs' replay (`BASALT_SAMPLE_OUT`)
      if sampleLogPath.isSome then logSample (outcomeCode r.outcome) (replayBytes bytes r)
      pure r.outcome
    campaign "bytes" step (runsOf argv) (discardRatioOf argv) (maxSecondsOf argv)

end BytesCtl
