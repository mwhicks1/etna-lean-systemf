import Lake
open Lake DSL

/-- A fuzz build (`-Kfuzz=1`, set by Basalt's `fuzz-run/build.sh`): the workload is instrumented as
code under test, and Basalt is required with its `fuzz` option for its `-O1` and `nat_hook.h`. -/
def fuzz : Bool := (get_config? fuzz).isSome
def fuzzOpts : Lean.NameMap String := if fuzz then ({} : Lean.NameMap String).insert `fuzz "1" else {}

/-- The flags of this package's compiled code under a fuzz build: SanitizerCoverage, `-O1` as in
Basalt's own fuzz targets, Basalt's `nat_hook.h` for `--cmp`, and the ignore list
`fuzz-run/build.sh` writes, which leaves the generator code out of libFuzzer's feedback. -/
def fuzzFlags : Array String :=
  if fuzz then #["-O1", "-fsanitize=fuzzer-no-link"] ++
    (match run_io (IO.getEnv "BASALT_NAT_HOOK") with
     | some h => #["-include", h]
     | none => #[]) ++
    (match run_io (IO.getEnv "FUZZ_SANCOV_IGNORELIST") with
     | some f => #[s!"-fsanitize-coverage-ignorelist={f}"]
     | none => #[])
  else #[]

require «etna-lean-systemf» from ".." with fuzzOpts

require basalt from git "https://github.com/hgoldstein95/basalt" @ "08d314691a93f5c749e1bf578cc0b4d1736104d6"
  with fuzzOpts

/-- A fuzz build lands in `.lake/build-fuzz`, so that it leaves `etna_basalt` and `basalt_plain` as
they were built. -/
package «etna-lean-systemf-basalt» where
  buildDir := if fuzz then ".lake" / "build-fuzz" else defaultBuildDir

/-- The System F workload's properties under Basalt generators (`BasaltSystemF.Gen`,
`BasaltSystemF.Naive`, `BasaltSystemF.Scoped`,
`BasaltSystemF.Props`). -/
@[default_target] lean_lib BasaltSystemF where
  roots := #[`BasaltSystemF.Gen, `BasaltSystemF.Naive, `BasaltSystemF.Scoped, `BasaltSystemF.Props,
    `BasaltSystemF.BytesBackend, `BasaltSystemF.Modes]
  moreLeancArgs := fuzzFlags

/-- `etna_basalt SystemF active <property|all> <strategy> [options]`. -/
@[default_target] lean_exe etna_basalt where
  root := `BasaltSystemF.Main

/-- The fuzz executable, `basalt_fuzz <generator>/<property> [flags]`: built only by Basalt's
`fuzz-run/build.sh`, which writes `fuzz-run/obj/link.rsp` (this platform's libFuzzer runtime) and
builds with `-Kfuzz`. -/
lean_exe basalt_fuzz where
  root := `BasaltSystemF.FuzzMain
  moreLeancArgs := fuzzFlags
  moreLinkArgs := #["@fuzz-run/obj/link.rsp"]

/-- `basalt_plain <generator>/<property> [flags]`: `basalt_fuzz`'s properties under uninstrumented
random testing (`--backend=io`), logged random testing (`--backend=record`), and `FuzzGen` on
random bytes (`--backend=bytes`). Built by `lake build`, outside the fuzz build. -/
@[default_target] lean_exe basalt_plain where
  root := `BasaltSystemF.PlainMain
