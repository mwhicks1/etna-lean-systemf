import Basalt.Fuzz.Measure
import Basalt.Fuzz.Runner
import Basalt.IO.Backend
import EtnaLean.SystemF.Spec
import BasaltSystemF.Props
/-!
# The `basalt_fuzz` executable

    basalt_fuzz [--backend=fuzz|io-cov|measure|…] <generator>/<property> [Basalt and libFuzzer flags]

Each of `BasaltSystemF.strategies`' generators with each property of `SystemF.Spec.props`, as
`etna_basalt` runs them in-process. Built by Basalt's `fuzz-run/build.sh`, never by `lake build`,
since it links libFuzzer; `etna_basalt` runs it for the `<generator><Mode>` strategies
(`BasaltSystemF.Modes`).
-/

open Basalt.Fuzz Basalt.PBT BasaltSystemF

def properties : List (String × Property) :=
  strategies.flatMap fun st => ((props SystemF.Spec.props).map fun (n, f) => (n, property st.gen f)).map fun (n, p) => (s!"{st.name}/{n}", p)

def main (args : List String) : IO Unit := do
  let (fuzz, others) := (registered_backends% : List Backend).partition (·.name == fuzzBackend.name)
  dispatch "basalt_fuzz" properties args (fuzz ++ others)
