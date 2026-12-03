import Lake

open Lake DSL

/-- Use-case layer: pure state machine, DCI roles/contexts, and ports. Depends only on the domain. -/
package JournalApplication

require JournalDomain from ".." / "domain"

@[default_target] lean_lib JournalApplication
