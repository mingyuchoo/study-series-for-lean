import MyLeanTUIProject

open MyLeanTUIProject.Ansi
open MyLeanTUIProject.Terminal
open MyLeanTUIProject.App

/-- Compile-time proof: initial TUI state satisfies cursor bounds invariant. -/
example : (AppState.initial 24 80).Valid :=
  AppState.initial_valid 24 80

/-- Compile-time proof: any single key event preserves cursor bounds invariant. -/
example (s : AppState) (k : Key) : (update s k).Valid :=
  update_valid s k

/-- Compile-time proof: empty list always clamps selection to `0`. -/
example (idx : Nat) : clampIndex idx 0 = 0 :=
  clampIndex_zero idx

/-- Compile-time proof: CSI arrow decoding matches ANSI standard. -/
example : decodeBytes [27, 91, 65] = .up :=
  rfl

example : decodeBytes [27, 91, 66] = .down :=
  rfl

private def assertEq [BEq α] [ToString α] (name : String) (actual expected : α) : IO Bool := do
  if actual == expected then
    IO.println s!"[PASS] {name}"
    return true
  else
    IO.eprintln s!"[FAIL] {name}: expected '{expected}', got '{actual}'"
    return false

private def assertTrue (name : String) (cond : Bool) : IO Bool :=
  assertEq name cond true

private def applyKeys (s : AppState) (keys : List Key) : AppState :=
  keys.foldl update s

private def stripAnsi (s : String) : String :=
  Id.run do
    let mut out : List Char := []
    let mut inEsc := false
    let mut inCsi := false
    for c in s.toList do
      if inCsi then
        if c.toNat >= 0x40 && c.toNat <= 0x7E then
          inCsi := false
      else if inEsc then
        if c == '[' then
          inCsi := true
        inEsc := false
      else if c.toNat == 27 then
        inEsc := true
      else
        out := c :: out
    return String.ofList out.reverse

private def allLinesHaveWidth (lines : Array String) (expectedWidth : Nat) : Bool :=
  lines.all fun line => (stripAnsi line).length == expectedWidth

def main : IO UInt32 := do
  let s0 := AppState.initial 24 80
  let sMoved := applyKeys s0 [.down, .down, .up]
  let sClampedTop := applyKeys s0 [.up, .up, .up]
  let sToggled := update s0 (.char ' ')
  let sAdded := applyKeys s0 [.char 'a', .char 'H', .char 'i', .char '!', .backspace, .enter]
  let sCancelled := applyKeys s0 [.char 'a', .char 'x', .esc]
  let sDeleted := applyKeys s0 [.char 'd']
  let sQuit := update s0 (.char 'q')
  let sLarge := AppState.initial 40 120
  let sLargeAdding := update sLarge (.char 'a')
  let sResized := resize s0 35 110
  let sSmall := AppState.initial 5 20
  let sEmptyTiny := { AppState.initial 7 40 with items := #[] }
  let rendered := renderPlain s0
  let lines80x24 := renderLines s0
  let lines120x40 := renderLines sLarge
  let linesAdding := renderLines sLargeAdding
  let linesResized := renderLines sResized
  let linesSmall := renderLines sSmall
  let linesEmptyTiny := renderLines sEmptyTiny
  let interactiveFrame := renderInteractive sLarge
  let results ←
    [assertEq "initial task count" s0.items.size 4, assertEq "initial done count" s0.doneCount 1,
            assertEq "navigate down/down/up" sMoved.selected 1,
            assertEq "clamp selection at top" sClampedTop.selected 0,
            assertEq "toggle first item off" sToggled.doneCount 0,
            assertEq "add task increments size" sAdded.items.size 5,
            assertEq "add task handles backspace" (sAdded.items[4]!.title) "Hi",
            assertEq "add task selects newly added item" sAdded.selected 4,
            assertEq "cancel add keeps item count" sCancelled.items.size 4,
            assertEq "delete removes selected task" sDeleted.items.size 3,
            assertTrue "quit sets shouldQuit" sQuit.shouldQuit,
            assertEq "decode Ctrl+C" (reprStr (decodeBytes [3])) (reprStr (Key.ctrl 'c')),
            assertEq "decode Enter" (reprStr (decodeBytes [13])) (reprStr Key.enter),
            assertEq "fitWidth exact length" (fitWidth "abc" 6).length 6,
            assertEq "truncate adds ellipsis" (truncate "abcdef" 4) "abc…",
            assertTrue "renderPlain includes title"
              ((rendered.splitOn "MyLeanTUIProject").length > 1),
            assertEq "renderLines fills 24 rows" lines80x24.size 24,
            assertTrue "renderLines fills 80 cols" (allLinesHaveWidth lines80x24 80),
            assertEq "renderLines fills 40 rows on large terminal" lines120x40.size 40,
            assertTrue "renderLines fills 120 cols on large terminal"
              (allLinesHaveWidth lines120x40 120),
            assertEq "renderLines fills 40 rows in adding mode" linesAdding.size 40,
            assertTrue "renderLines fills 120 cols in adding mode"
              (allLinesHaveWidth linesAdding 120),
            assertEq "resize updates rendered row count" linesResized.size 35,
            assertTrue "resize updates rendered col width" (allLinesHaveWidth linesResized 110),
            assertEq "renderLines fits small 5x20 height" linesSmall.size 5,
            assertTrue "renderLines fits small 5x20 width" (allLinesHaveWidth linesSmall 20),
            assertEq "renderLines fits empty 7x40 height" linesEmptyTiny.size 7,
            assertTrue "renderLines fits empty 7x40 width" (allLinesHaveWidth linesEmptyTiny 40),
            assertTrue "renderInteractive omits clearToEndOfLine on full frame"
              ((interactiveFrame.splitOn clearToEndOfLine).length == 1)].mapM
        id
  if results.all id then
    IO.println s!"All {results.length} tests passed."
    return 0
  else
    IO.eprintln "Some tests failed."
    return 1
