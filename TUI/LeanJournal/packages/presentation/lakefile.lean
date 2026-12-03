import Lake

open Lake DSL

/-- Interface-adapter layer: pure, device-independent view (`Session → Frame`). -/
package JournalPresentation

require JournalApplication from ".." / "application"

@[default_target] lean_lib JournalPresentation
