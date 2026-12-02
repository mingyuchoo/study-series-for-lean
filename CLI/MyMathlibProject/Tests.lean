import MyMathlibProject

/-- Compile-time verification that `hello` equals `"world"`. -/
example : hello = "world" :=
  rfl

private def assertEq [BEq α] [ToString α] (name : String) (actual expected : α) : IO Bool := do
  if actual == expected then
    IO.println s!"[PASS] {name}"
    return true
  else
    IO.eprintln s!"[FAIL] {name}: expected '{expected}', got '{actual}'"
    return false

def main : IO UInt32 := do
  let results ←
    [assertEq "hello equals world" hello "world",
            assertEq "greeting message format" s!"Hello, {hello}!" "Hello, world!"].mapM
        id
  if results.all id then
    IO.println s!"All {results.length} tests passed."
    return 0
  else
    IO.eprintln "Some tests failed."
    return 1
