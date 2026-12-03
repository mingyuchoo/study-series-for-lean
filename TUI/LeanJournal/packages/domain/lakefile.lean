import Lake

open Lake DSL

/-- Innermost layer: pure domain model. Depends on nothing. -/
package JournalDomain

@[default_target] lean_lib JournalDomain
