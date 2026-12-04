import Lean

/-! Definition-level test coverage of the pure layers.

Lean has no line or branch coverage tool, so the rule checked here is one that can be decided
from the compiled environment: every public pure function of the layers below is named by a
test declaration (a module under `Tests`) or stated in a theorem of its own layer. A function
that only runs because a key press reaches it does not count; it has to be called directly.

Run with `lake exe coverage` (add `--list` to print every function with its status). -/

open Lean

namespace Coverage

/-- Module prefixes of the pure layers. `JournalInfrastructure` and `Main` do the IO. -/
def pureRoots : List Name :=
  [`JournalDomain, `JournalApplication, `JournalPresentation, `JournalTerminal, `JournalPersistence,
    `LeanJournal.Cli]

/-- Why the key handlers are left out: they are specified by what a key press does to the
session and the screen (`Tests.press`), which survives moving code between handlers. -/
def transitions : String :=
  "key handler; driven through `step` by key presses"

/-- Modules left out, each with the reason. -/
def exemptModules : List (Name × String) :=
  [(`JournalPresentation.Wording.English, "wording table; reached through `Wording`"),
    (`JournalPresentation.Wording.Korean, "wording table; reached through `Wording`"),
    (`JournalApplication.Transitions.Commands, transitions),
    (`JournalApplication.Transitions.Editing, transitions),
    (`JournalApplication.Transitions.Emacs, transitions),
    (`JournalApplication.Transitions.Helix, transitions),
    (`JournalApplication.Transitions.Lookup, transitions),
    (`JournalApplication.Transitions.Navigation, transitions),
    (`JournalApplication.Transitions.Saving, transitions)]

/-- Single functions left out, each with the reason. -/
def exemptDeclarations : List (Name × String) :=
  []

def testRoot : Name :=
  `Tests

/-- Types whose presence in a signature marks a declaration as effectful. -/
def effectTypes : List Name :=
  [``IO, ``BaseIO, ``EIO, ``IO.RealWorld]

def moduleOf? (env : Environment) (name : Name) : Option Name :=
  (env.getModuleIdxFor? name).bind fun idx => env.header.moduleNames[idx.toNat]?

def isPureModule (module : Name) : Bool :=
  pureRoots.any (·.isPrefixOf module) && !exemptModules.any (·.1 == module)

/-- Whether the source range of `inner` lies inside that of `outer` (a `where` helper). -/
def within (env : Environment) (inner outer : Name) : Bool :=
  match declRangeExt.find? env inner, declRangeExt.find? env outer with
  | some a, some b =>
    let start := b.range.pos
    let stop := b.range.endPos
    (start.line < a.range.pos.line ||
        start.line == a.range.pos.line && start.column ≤ a.range.pos.column) &&
      (a.range.endPos.line < stop.line ||
        a.range.endPos.line == stop.line && a.range.endPos.column ≤ stop.column)
  | _, _ => false

/-- Whether the declaration is written by hand as its own `def`: generated helpers share
the source range of the declaration they come from, or have none. -/
def isHandWritten (env : Environment) (name : Name) : Bool :=
  match declRangeExt.find? env name with
  | none => false
  | some _ =>
    match name with
    | .str parent _ => !(env.contains parent && within env name parent)
    | _ => true

/-- Whether the type is a function type, after any universally quantified implicit binders. -/
def takesArguments (type : Expr) : Bool :=
  type.isForall

/-- The functions the rule applies to. -/
def subjects (env : Environment) : Array Name :=
  let names :=
    env.constants.fold (init := #[]) fun acc name info =>
      let isFunction :=
        match info with
        | .defnInfo _ | .opaqueInfo _ => true
        | _ => false
      let pure? := (moduleOf? env name).any isPureModule
      if
          isFunction && pure? && !isPrivateName name && !name.isInternalDetail &&
            !Meta.isInstanceCore env name &&
            !env.isProjectionFn name &&
            !isAuxRecursor env name &&
            !isNoConfusion env name &&
            isHandWritten env name &&
            takesArguments info.type &&
            !effectTypes.any (info.type.getUsedConstantsAsSet.contains ·) &&
            !exemptDeclarations.any (·.1 == name) then
        acc.push name
      else acc
  names.qsort fun a b => a.toString < b.toString

/-- Every constant named by a test declaration or by the statement of a pure-layer theorem. -/
def witnessed (env : Environment) : NameSet :=
  env.constants.fold (init := {}) fun acc name info =>
    match moduleOf? env name with
    | none => acc
    | some module =>
      if testRoot.isPrefixOf module then
        let acc := info.type.getUsedConstants.foldl (init := acc) fun acc used => acc.insert used
        match info.value? (allowOpaque := true) with
        | some value => value.getUsedConstants.foldl (init := acc) fun acc used => acc.insert used
        | none => acc
      else
        match info with
        | .thmInfo _ =>
          if isPureModule module then
            info.type.getUsedConstants.foldl (init := acc) fun acc used => acc.insert used
          else acc
        | _ => acc

end Coverage

open Coverage in
unsafe def main (args : List String) : IO UInt32 := do
  enableInitializersExecution
  initSearchPath (← findSysroot)
  let env ← importModules #[{ module := `Tests }, { module := `LeanJournal }] {} (loadExts := true)
  let all := subjects env
  let seen := witnessed env
  let missing := all.filter (!seen.contains ·)
  if args.contains "--list" then
    for name in all do
      IO.println s!"{if seen.contains name then "ok  " else "MISS"} {name}"
  let covered := all.size - missing.size
  IO.println s!"Pure functions with a direct test or theorem: {covered}/{all.size}"
  IO.println s!"Left out: {exemptModules.length} modules, {exemptDeclarations.length} functions"
  if args.contains "--list" then
    for (name, reason) in exemptModules ++ exemptDeclarations do
      IO.println s!"SKIP {name} ({reason})"
  if missing.isEmpty then
    return 0
  else
    let mut lastModule := Name.anonymous
    for name in
      missing.qsort fun a b =>
        ((moduleOf? env a).getD .anonymous).toString <
          ((moduleOf? env b).getD .anonymous).toString do
      let module := (moduleOf? env name).getD .anonymous
      if module != lastModule then
        IO.eprintln s!"{module}"
        lastModule := module
      IO.eprintln s!"  {name}"
    IO.eprintln s!"{missing.size} pure functions have no direct test or theorem."
    return 1
