import Basalt.PBT.Property
import EtnaLean.Runner
import EtnaLean.SystemF.Props
import BasaltSystemF.Gen
import BasaltSystemF.Naive
import BasaltSystemF.Scoped
/-!
# ETNA System F: the workload's properties as Basalt properties

As etna-lean-stlc's `BasaltStlc.Props`: `property gT f` draws the one `Term` argument from `gT`,
then evaluates the workload's property `f` (a field of `Props`): `none` is `assume false` (a
discard), `some b` is `check b`. A failure's message is the JSON array of the input's `repr`, written
as `Etna.runMain` writes its `counterexample`.
-/

namespace BasaltSystemF
open SystemF Basalt.PBT

/-- A Basalt term generator, usable at any interpretation. -/
abbrev TermGen := (G : Type → Type) → [Gen G] → G Term

/-- A strategy: a named term generator, and the `size` the runner reports for it. -/
structure Strategy where
  name : String
  gen : TermGen
  size : Nat

/-- The size `basaltTypedSized` runs at: the depth of the workload's `bespoke`
(`genExactTyp 5 Empty`, `genExactTerm 5 Empty`). -/
def sizedDepth : Nat := 5

def basaltTypedSized : Strategy :=
  ⟨"basaltTypedSized", fun G _ => (genTypedSized : WithSize G Term).run sizedDepth, sizedDepth⟩

/-- The weak generator (`BasaltSystemF.Naive`): untyped terms of depth at most `sizedDepth`. -/
def basaltNaive : Strategy := ⟨"basaltNaive", fun _ _ => genTermNaive sizedDepth, sizedDepth⟩

/-- Well-scoped, untyped closed terms (`BasaltSystemF.Scoped`) of depth at most `sizedDepth`:
between `basaltNaive` and `basaltTypedSized`. -/
def basaltScoped : Strategy := ⟨"basaltScoped", fun _ _ => genTermScoped sizedDepth 0 0, sizedDepth⟩

/-- The Basalt strategies (no unbounded `basaltTyped`, unlike STLC: see the README). -/
def strategies : List Strategy := [basaltTypedSized, basaltNaive, basaltScoped]

/-- With `BASALT_DESCRIBE` set, every test fails with `<pass|fail|discard> <inputs>`, so that a
replay by Basalt's `measure` backend reports every test's inputs, not only a failing one's. -/
initialize describeMode : Bool ← return (← IO.getEnv "BASALT_DESCRIBE").isSome

/-- The property's result as a Basalt test: `none` discards, `some b` checks `b`. -/
def verdict [Gen G] (r : Option Bool) (inputs : Unit → List String) : PropM G Unit :=
  let shown (_ : Unit) : String := "[" ++ ", ".intercalate ((inputs ()).map Etna.jsonStr) ++ "]"
  if describeMode then
    let tag := match r with | none => "discard" | some true => "pass" | some false => "fail"
    throw (.fail s!"{tag} {shown ()}")
  else match r with
  | none => assume false
  | some b => check b ⟨shown⟩

/-- The property `f` as a Basalt property, its one `Term` argument drawn from `gT` (and nothing
else drawn, so the runner can draw the input again from the same state to shrink it). -/
def property (gT : TermGen) (f : Term → Option Bool) : Property := fun G _ => do
  let t ← generate (gT G)
  verdict (f t) fun _ => [reprStr t]

/-- One variant's properties `p`, by name. -/
def props (p : Props) : List (String × (Term → Option Bool)) :=
  [("SinglePreserve", p.SinglePreserve), ("MultiPreserve", p.MultiPreserve)]

end BasaltSystemF
