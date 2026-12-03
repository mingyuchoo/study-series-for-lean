import Lake

open Lake DSL

/-- Interface-adapter layer: the pure terminal wire protocol (`Frame → ANSI`, bytes → `Key`). -/
package JournalTerminal

require JournalApplication from ".." / "application"

require JournalPresentation from ".." / "presentation"

@[default_target] lean_lib JournalTerminal
