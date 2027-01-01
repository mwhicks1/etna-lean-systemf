import Basalt.Combinators
import EtnaLean.SystemF.Base
/-!
# ETNA System F: a naive Basalt term generator

The Basalt counterpart of the workload's Plausible `typeBased` strategy (derived `Arbitrary` for
`Typ` and `Term`): every constructor uniformly, recursion bounded by a depth, indices drawn from
`0 … indexRange` whatever the context, so most terms are ill-typed and the properties discard them.
It is the weak generator against which coverage guidance is measured.
-/

namespace BasaltSystemF
open SystemF Typ Term

/-- The range of a naive variable's or type variable's index. -/
def indexRange : Nat := 3

/-- A type of depth at most `d`, every constructor equally likely. -/
def genTypNaive [Gen G] : Nat → G Typ
  | 0 => oneOf! [fun _ => pure Top, fun _ => TVar <$> chooseNat 0 indexRange]
  | d + 1 => oneOf! [
      fun _ => pure Top,
      fun _ => TVar <$> chooseNat 0 indexRange,
      fun _ => do return Arr (← genTypNaive d) (← genTypNaive d),
      fun _ => do return All (← genTypNaive d) (← genTypNaive d)]

/-- A term of depth at most `d`, every constructor equally likely, untyped. -/
def genTermNaive [Gen G] : Nat → G Term
  | 0 => Var <$> chooseNat 0 indexRange
  | d + 1 => oneOf! [
      fun _ => Var <$> chooseNat 0 indexRange,
      fun _ => do return Abs (← genTypNaive d) (← genTermNaive d),
      fun _ => do return App (← genTermNaive d) (← genTermNaive d),
      fun _ => do return TAbs (← genTypNaive d) (← genTermNaive d),
      fun _ => do return TApp (← genTermNaive d) (← genTypNaive d)]

end BasaltSystemF
