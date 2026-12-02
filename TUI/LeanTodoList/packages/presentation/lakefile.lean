import Lake

open Lake DSL

/-- Interface-adapter layer: pure, device-independent view (`Session → Frame`). -/
package TodoPresentation

require TodoApplication from ".." / "application"

@[default_target] lean_lib TodoPresentation
