import JournalDomain.Date

namespace JournalDomain

/-- Workflow keyword at the start of a heading, as written by Org and Logseq. -/
inductive Marker where
  | todo
  | doing
  | now
  | later
  | waiting
  | done
  | canceled
  deriving Repr, BEq, DecidableEq, Inhabited

namespace Marker

def label : Marker → String
  | .todo => "TODO"
  | .doing => "DOING"
  | .now => "NOW"
  | .later => "LATER"
  | .waiting => "WAITING"
  | .done => "DONE"
  | .canceled => "CANCELED"

def parse? : String → Option Marker
  | "TODO" => some .todo
  | "DOING" => some .doing
  | "NOW" => some .now
  | "LATER" => some .later
  | "WAITING" => some .waiting
  | "DONE" => some .done
  | "CANCELED" | "CANCELLED" => some .canceled
  | _ => none

/-- Whether work on the block is still outstanding. -/
def isOpen : Marker → Bool
  | .done | .canceled => false
  | _ => true

/-- The workflow cycle: plain → `TODO` → `DOING` → `DONE` → plain. -/
def cycle : Option Marker → Option Marker
  | none => some .todo
  | some .todo | some .later => some .doing
  | some .doing | some .now | some .waiting => some .done
  | some .done | some .canceled => none

/-- Starting from a plain block, four presses of the cycle key come back to plain. -/
theorem cycle_returns : cycle (cycle (cycle (cycle none))) = none :=
  rfl

end Marker

/-- Kind of planning timestamp attached to a block. -/
inductive Planning where
  | scheduled
  | deadline
  deriving Repr, BEq, DecidableEq

def Planning.keyword : Planning → String
  | .scheduled => "SCHEDULED"
  | .deadline => "DEADLINE"

/-- Entity: one outline block, i.e. an Org heading with the raw lines below it.
`level` is the number of stars; nesting is expressed by levels, as in the file itself. -/
structure Block where
  level : Nat := 1
  marker : Option Marker := none
  title : String := ""
  /-- Lines between this heading and the next one, kept verbatim. -/
  body : List String := []
  deriving Repr, BEq, DecidableEq, Inhabited

namespace Block

/-- Split heading text into its workflow keyword and the rest. -/
def parseHead (text : String) : Option Marker × String :=
  let chars := text.toList
  let word := chars.takeWhile (· != ' ')
  match Marker.parse? (String.ofList word), chars.drop word.length with
  | some marker, [] => (some marker, "")
  | some marker, _ :: rest => (some marker, String.ofList rest)
  | none, _ => (none, text)

/-- The heading as the user types it: keyword followed by the title. -/
def headText (b : Block) : String :=
  match b.marker with
  | none => b.title
  | some marker => if b.title.isEmpty then marker.label else marker.label ++ " " ++ b.title

/-- Replace keyword and title from typed heading text. -/
def withHead (b : Block) (text : String) : Block :=
  let (marker, title) := parseHead text
  { b with
    marker := marker, title := title }

def cycleMarker (b : Block) : Block :=
  { b with marker := Marker.cycle b.marker }

def isOpen (b : Block) : Bool :=
  (b.marker.map Marker.isOpen).getD false

/-- Heading and body together, for searching and link extraction. -/
def fullText (b : Block) : String :=
  String.intercalate "\n" (b.headText :: b.body)

/-! ### Properties drawer (`:collapsed: true` and `:id: <uuid>`, as Logseq writes them) -/

private def collapsedLine : String :=
  ":collapsed: true"

private def isPlanningLine (line : String) : Bool :=
  ["SCHEDULED:", "DEADLINE:", "CLOSED:"].any (Text.hasPrefix (Text.trim line))

/-- Whether the block's children are folded away. -/
def collapsed (b : Block) : Bool :=
  b.body.any fun line => Text.trim line == collapsedLine

private def dropEmptyDrawer : List String → List String
  | first :: second :: rest =>
    if Text.trim first == ":PROPERTIES:" && Text.trim second == ":END:" then rest
    else first :: dropEmptyDrawer (second :: rest)
  | lines => lines

/-- Put the property line `entry` into the drawer, creating the drawer (below any
planning lines) when the block has none. -/
private def addProperty (entry : String) : List String → List String
  | [] => [":PROPERTIES:", entry, ":END:"]
  | line :: rest =>
    if Text.trim line == ":PROPERTIES:" then line :: entry :: rest
    else
      if isPlanningLine line then line :: addProperty entry rest
      else ":PROPERTIES:" :: entry :: ":END:" :: line :: rest

/-- Fold or unfold the block by editing its properties drawer. -/
def setCollapsed (b : Block) (value : Bool) : Block :=
  if value == b.collapsed then b
  else
    if value then { b with body := addProperty collapsedLine b.body }
    else
      { b with body := dropEmptyDrawer (b.body.filter fun line => Text.trim line != collapsedLine) }

/-- The lines inside the block's (first) properties drawer. -/
private def drawerLines : List String → Bool → List String
  | [], _ => []
  | line :: rest, inside =>
    let text := (Text.trim line).toUpper
    if inside then if text == ":END:" then [] else line :: drawerLines rest true
    else drawerLines rest (text == ":PROPERTIES:")

/-- The block's `:id:` property: the name `((id))` references find it by. -/
def id? (b : Block) : Option String :=
  (drawerLines b.body false).findSome? fun line =>
    let chars := (Text.trim line).toList
    if (String.ofList (chars.take 4)).toLower == ":id:" then
      let value := Text.trim (String.ofList (chars.drop 4))
      if value.isEmpty then none else some value
    else none

/-- Give the block an `:id:` property, unless it already has one. -/
def withId (b : Block) (id : String) : Block :=
  if b.id?.isSome then b else { b with body := addProperty s!":id: {id}" b.body }

private def displayLines : List String → Bool → Bool → List String
  | [], _, _ => []
  | line :: rest, inDrawer, inBlock =>
    let text := Text.trim line
    let chars := text.toList
    if inBlock then line :: displayLines rest false (!Text.hasPrefix text.toLower "#+end_")
    else
      if inDrawer then displayLines rest (text.toUpper != ":END:") false
      else
        if text.isEmpty then displayLines rest false false
        else
          if
              chars.length > 2 && chars.head? == some ':' && chars.getLast? == some ':' &&
                chars.all (· != ' ') then
            displayLines rest true false
          else line :: displayLines rest false (Text.hasPrefix text.toLower "#+begin_")

/-- Body lines worth showing: drawers and blank lines are left out, except inside
`#+BEGIN_…` blocks, which are kept line for line. -/
def displayBody (b : Block) : List String :=
  displayLines b.body false false

/-! ### Planning (`SCHEDULED:` / `DEADLINE:`) -/

private def planningPrefix (kind : Planning) : List Char :=
  (kind.keyword ++ ": <").toList

/-- The date of the block's `SCHEDULED:` or `DEADLINE:` timestamp. -/
def planned? (b : Block) (kind : Planning) : Option Date :=
  b.body.findSome? fun line =>
    let chars := line.toList
    (Text.findSub chars (planningPrefix kind)).bind fun idx =>
      Date.ofIso? (String.ofList ((chars.drop (idx + (planningPrefix kind).length)).take 10))

/-- Rewrite the first line carrying a `kind` timestamp; `none` when no line has one. -/
private def replan (kind : Planning) (stamp : String) : List String → Option (List String)
  | [] => none
  | line :: rest =>
    let chars := line.toList
    match Text.findSub chars (planningPrefix kind) with
    | some idx =>
      let after := ((chars.drop idx).dropWhile (· != '>')).drop 1
      let updated := Text.trim (String.ofList (chars.take idx ++ stamp.toList ++ after))
      some (if updated.isEmpty then rest else updated :: rest)
    | none => (replan kind stamp rest).map (line :: ·)

/-- Set (or with `none`, remove) the block's planning timestamp of the given kind. -/
def plan (b : Block) (kind : Planning) (date : Option Date) : Block :=
  let stamp := (date.map fun d => s!"{kind.keyword}: {d.stamp}").getD ""
  match replan kind stamp b.body with
  | some body => { b with body := body }
  | none => if stamp.isEmpty then b else { b with body := stamp :: b.body }

end Block

end JournalDomain
