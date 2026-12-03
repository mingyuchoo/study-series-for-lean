import Tests.Harness

/-! Domain layer: value objects, the task entity and the checklist aggregate. -/

namespace Tests.DomainSpec

open JournalDomain

/-- Compile-time proof: toggling a status twice is the identity. -/
example (s : TaskStatus) : s.toggle.toggle = s :=
  TaskStatus.toggle_toggle s

private def sample : TaskList :=
  TaskList.ofTitles [("alpha", .todo), ("  ", .todo), ("beta", .done), ("gamma", .todo)]

private def titles (l : TaskList) : List String :=
  l.items.toList.map fun item => item.title.text

def suite : List (IO Bool) :=
  [assertEq "TaskTitle.parse? trims whitespace" ((TaskTitle.parse? "  buy milk ").map (·.text))
      (some "buy milk"),
    assertTrue "TaskTitle.parse? rejects blank input" (TaskTitle.parse? "   ").isNone,
    assertEq "TaskList.ofTitles drops blank titles" (titles sample) ["alpha", "beta", "gamma"],
    assertEq "TaskList.doneCount" sample.doneCount 1,
    assertEq "TaskList.toggleAt completes a task"
      ((sample.toggleAt 0).map fun (_, l) => l.doneCount) (some 2),
    assertTrue "TaskList.toggleAt rejects a bad index" (sample.toggleAt 3).isNone,
    assertEq "TaskList.removeAt returns the removed task"
      ((sample.removeAt 1).map fun (item, l) => (item.title.text, titles l))
      (some ("beta", ["alpha", "gamma"])),
    assertEq "TaskList.insertAt clamps past the end"
      (titles (sample.insertAt 99 { title := (TaskTitle.parse? "omega").get! }))
      ["alpha", "beta", "gamma", "omega"],
    assertEq "TaskList.swapWithNext reorders neighbours"
      ((sample.swapWithNext 0).map fun (_, _, l) => titles l) (some ["beta", "alpha", "gamma"]),
    assertTrue "TaskList.swapWithNext rejects the last task" (sample.swapWithNext 2).isNone,
    assertEq "TaskList.clearDone reports the removed count"
      ((fun (n, l) => (n, titles l)) sample.clearDone) (1, ["alpha", "gamma"])]

end Tests.DomainSpec
