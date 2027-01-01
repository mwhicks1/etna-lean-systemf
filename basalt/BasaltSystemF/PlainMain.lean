import Basalt.Fuzz.SampleLog
import Basalt.IO.Backend
import EtnaLean.SystemF.Spec
import BasaltSystemF.Props
import BasaltSystemF.BytesBackend
/-!
# The `basalt_plain` executable

    basalt_plain [--backend=io|record|bytes] <generator>/<property> [-runs=N] [-seed=N] [-max_total_time=S]

`basalt_fuzz`'s properties, uninstrumented: `io` is random testing, the fair baseline for its
backends; `record` is Basalt's logged random testing, for the measurement runs (`etna-measure.py`);
`bytes` is `FuzzGen` on random bytes (`BasaltSystemF.BytesBackend`).
-/

open Basalt Basalt.PBT BasaltSystemF

def properties : List (String × Property) :=
  strategies.flatMap fun st => ((props SystemF.Spec.props).map fun (n, f) => (n, property st.gen f)).map fun (n, p) => (s!"{st.name}/{n}", p)

/-- Random testing at `IO`, seeded and time-limited by `basalt_fuzz`'s flags. -/
def plainBackend : Backend where
  name := "io"
  campaign T argv := do
    if let some n := (flagValue? argv "-seed=").bind String.toNat? then
      if n != 0 then ioGen.set (SplitMix.ofSeed n.toUInt64)
    campaign "IO" (runProp (T IO)) (runsOf argv) (discardRatioOf argv) (maxSecondsOf argv)

def main (args : List String) : IO Unit :=
  dispatch "basalt_plain" properties args [plainBackend, Basalt.Fuzz.recordBackend, BytesCtl.backend]
