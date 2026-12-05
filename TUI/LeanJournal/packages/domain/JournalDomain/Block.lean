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
  let len := text.utf8ByteSize
  if len == 0 then (none, text)
  else
    Id.run do
      -- Workflow keywords are all ASCII uppercase of length 3..9.
      let mut stop := len
      let limit := min len 10
      for i in [0:limit] do
        if h : i < len then
          let b := Text.byteAt text i h
          if b == 32 then
            stop := i
            break
          if b < 65 || b > 90 then
            return (none, text)
      if stop > 9 then
        return (none, text)
      let word := String.Pos.Raw.extract text ⟨0⟩ ⟨stop⟩
      match Marker.parse? word with
      | some marker =>
        if stop == len then
          return (some marker, "")
        else
          return (some marker, String.Pos.Raw.extract text ⟨stop + 1⟩ ⟨len⟩)
      | none =>
        return (none, text)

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
  let s := line.trimAscii
  s.startsWith "SCHEDULED:" || s.startsWith "DEADLINE:" || s.startsWith "CLOSED:"

/-- Whether the block's children are folded away. -/
def collapsed (b : Block) : Bool :=
  b.body.any fun line => line.trimAscii == collapsedLine.toSlice

private def dropEmptyDrawer (lines : List String) : List String :=
  go [] lines
where go (acc : List String) : List String → List String
    | first :: second :: rest =>
      if first.trimAscii == ":PROPERTIES:".toSlice && second.trimAscii == ":END:".toSlice then
        acc.reverseAux rest
      else go (first :: acc) (second :: rest)
    | rest => acc.reverseAux rest

/-- Put the property line `entry` into the drawer, creating the drawer (below any
planning lines) when the block has none. -/
private def addProperty (entry : String) (lines : List String) : List String :=
  go [] lines
where go (acc : List String) : List String → List String
    | [] => acc.reverseAux [":PROPERTIES:", entry, ":END:"]
    | line :: rest =>
      if line.trimAscii == ":PROPERTIES:".toSlice then acc.reverseAux (line :: entry :: rest)
      else
        if isPlanningLine line then go (line :: acc) rest
        else acc.reverseAux (":PROPERTIES:" :: entry :: ":END:" :: line :: rest)

/-- Fold or unfold the block by editing its properties drawer. -/
def setCollapsed (b : Block) (value : Bool) : Block :=
  if value == b.collapsed then b
  else
    if value then { b with body := addProperty collapsedLine b.body }
    else
      { b with
        body :=
          dropEmptyDrawer (b.body.filter fun line => line.trimAscii != collapsedLine.toSlice) }

/-- Scan the block's first properties drawer for `:id:` without allocating intermediate strings. -/
private def findIdInDrawer : List String → Bool → Option String
  | [], _ => none
  | line :: rest, inside =>
    let trimmed := line.trimAscii
    if inside then
      if trimmed.eqIgnoreAsciiCase ":END:".toSlice then none
      else
        if (trimmed.take 4).eqIgnoreAsciiCase ":id:".toSlice then
          let value := (trimmed.drop 4).trimAscii
          if value.isEmpty then findIdInDrawer rest true else some value.toString
        else findIdInDrawer rest true
    else findIdInDrawer rest (trimmed.eqIgnoreAsciiCase ":PROPERTIES:".toSlice)

/-- The block's `:id:` property: the name `((id))` references find it by. -/
def id? (b : Block) : Option String :=
  findIdInDrawer b.body false

/-- Give the block an `:id:` property, unless it already has one. -/
def withId (b : Block) (id : String) : Block :=
  if b.id?.isSome then b else { b with body := addProperty s!":id: {id}" b.body }

/-- Whether a trimmed line has the shape `:NAME:` (a drawer header, > 2 chars, no spaces). -/
private def isDrawerStart (s : String.Slice) : Bool :=
  s.utf8ByteSize > 2 && s.startsWith ":" && s.endsWith ":" && !s.contains ' '

private def displayLines (lines : List String) : List String :=
  Id.run do
    let mut out : Array String := #[]
    let mut inDrawer := false
    let mut inBlock := false
    for line in lines do
      let text := line.trimAscii
      if inBlock then
        out := out.push line
        inDrawer := false
        inBlock := !(text.take 6).eqIgnoreAsciiCase "#+end_".toSlice
      else if inDrawer then
        inDrawer := !text.eqIgnoreAsciiCase ":END:".toSlice
        inBlock := false
      else if text.isEmpty then
        inDrawer := false
        inBlock := false
      else if isDrawerStart text then
        inDrawer := true
        inBlock := false
      else
        out := out.push line
        inDrawer := false
        inBlock := (text.take 8).eqIgnoreAsciiCase "#+begin_".toSlice
    return out.toList

/-- Body lines worth showing: drawers and blank lines are left out, except inside
`#+BEGIN_…` blocks, which are kept line for line. -/
def displayBody (b : Block) : List String :=
  displayLines b.body

/-! ### Planning (`SCHEDULED:` / `DEADLINE:`) -/

private def planningPrefixStr : Planning → String
  | .scheduled => "SCHEDULED: <"
  | .deadline => "DEADLINE: <"

private def planningPrefix (kind : Planning) : List Char :=
  (planningPrefixStr kind).toList

/-- The date of the block's `SCHEDULED:` or `DEADLINE:` timestamp. -/
def planned? (b : Block) (kind : Planning) : Option Date :=
  let pre := planningPrefixStr kind
  let preLen := pre.utf8ByteSize
  b.body.findSome? fun line =>
    (Text.findSubByte line pre).bind fun idx =>
      let start := idx + preLen
      let stop := start + 10
      if stop ≤ line.utf8ByteSize then Date.ofIso? (String.Pos.Raw.extract line ⟨start⟩ ⟨stop⟩)
      else none

/-- Rewrite the first line carrying a `kind` timestamp; `none` when no line has one. -/
private def replan (kind : Planning) (stamp : String) (lines : List String) :
    Option (List String) :=
  go (planningPrefix kind) [] lines
where go (prefixChars : List Char) (acc : List String) : List String → Option (List String)
    | [] => none
    | line :: rest =>
      let chars := line.toList
      match Text.findSub chars prefixChars with
      | some idx =>
        let after := ((chars.drop idx).dropWhile (· != '>')).drop 1
        let updated := (String.ofList (chars.take idx ++ stamp.toList ++ after)).trimAscii.toString
        some (acc.reverseAux (if updated.isEmpty then rest else updated :: rest))
      | none => go prefixChars (line :: acc) rest

/-- Set (or with `none`, remove) the block's planning timestamp of the given kind. -/
def plan (b : Block) (kind : Planning) (date : Option Date) : Block :=
  let stamp := (date.map fun d => s!"{kind.keyword}: {d.stamp}").getD ""
  match replan kind stamp b.body with
  | some body => { b with body := body }
  | none => if stamp.isEmpty then b else { b with body := stamp :: b.body }

end Block

end JournalDomain
