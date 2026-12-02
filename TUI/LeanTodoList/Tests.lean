import Tests.ApplicationSpec
import Tests.DomainSpec
import Tests.InfrastructureSpec
import Tests.PresentationSpec

/-- Run every layer's suite; exit non-zero if any assertion fails. -/
def main : IO UInt32 := do
  let results ←
    (Tests.DomainSpec.suite ++ Tests.ApplicationSpec.suite ++ Tests.PresentationSpec.suite ++
            Tests.InfrastructureSpec.suite).mapM
        id
  if results.all id then
    IO.println s!"All {results.length} tests passed."
    return 0
  else
    IO.eprintln "Some tests failed."
    return 1
