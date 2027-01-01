import Basalt.Combinators
import EtnaLean.SystemF.Base
/-!
# ETNA System F: a well-scoped Basalt term generator

Between `BasaltSystemF.Naive` and `genTypedSized`: closed terms whose every term and type variable
is bound, with typing left to chance.
-/

namespace BasaltSystemF
open SystemF Typ Term

/-- `genTypScoped d k`: a type of depth at most `d` under `k` type binders, well scoped: every
`TVar`'s index is below the number of type binders around it (an `All`'s body is under one more).
The constructors are `genTypNaive`'s, equally likely, except that `TVar` is left out with no type
binder in scope; bounds are arbitrary. -/
def genTypScoped [Gen G] : Nat → Nat → G Typ
  | 0, 0 => pure Top
  | 0, k + 1 => oneOf! [fun _ => pure Top, fun _ => TVar <$> chooseNat 0 k]
  | d + 1, 0 => oneOf! [
      fun _ => pure Top,
      fun _ => do return Arr (← genTypScoped d 0) (← genTypScoped d 0),
      fun _ => do return All (← genTypScoped d 0) (← genTypScoped d 1)]
  | d + 1, k + 1 => oneOf! [
      fun _ => pure Top,
      fun _ => TVar <$> chooseNat 0 k,
      fun _ => do return Arr (← genTypScoped d (k + 1)) (← genTypScoped d (k + 1)),
      fun _ => do return All (← genTypScoped d (k + 1)) (← genTypScoped d (k + 2))]

/-- `genTermScoped d n k`: a term of depth at most `d` under `n` term binders and `k` type
binders, well scoped as `getVar` and `getBound` count: every `Var`'s index is below the number of
`Abs` around it, every type variable's below the number of `TAbs` and `All` around it, so the term
is well formed (`wfTerm`) and only its typing is left to chance. The constructors are
`genTermNaive`'s, equally likely, except that `Var` is left out with no term binder in scope; at
depth 0 with none, the term is the smallest closed one, `Abs Top (Var 0)`. Annotations and type
arguments are `genTypScoped`'s. -/
def genTermScoped [Gen G] : Nat → Nat → Nat → G Term
  | 0, 0, _ => pure (Abs Top (Var 0))
  | 0, n + 1, _ => Var <$> chooseNat 0 n
  | d + 1, 0, k => oneOf! [
      fun _ => do return Abs (← genTypScoped d k) (← genTermScoped d 1 k),
      fun _ => do return App (← genTermScoped d 0 k) (← genTermScoped d 0 k),
      fun _ => do return TAbs (← genTypScoped d k) (← genTermScoped d 0 (k + 1)),
      fun _ => do return TApp (← genTermScoped d 0 k) (← genTypScoped d k)]
  | d + 1, n + 1, k => oneOf! [
      fun _ => Var <$> chooseNat 0 n,
      fun _ => do return Abs (← genTypScoped d k) (← genTermScoped d (n + 2) k),
      fun _ => do return App (← genTermScoped d (n + 1) k) (← genTermScoped d (n + 1) k),
      fun _ => do return TAbs (← genTypScoped d k) (← genTermScoped d (n + 1) (k + 1)),
      fun _ => do return TApp (← genTermScoped d (n + 1) k) (← genTypScoped d k)]

end BasaltSystemF
