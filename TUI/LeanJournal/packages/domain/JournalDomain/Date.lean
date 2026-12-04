import JournalDomain.Text

namespace JournalDomain

/-- Value object: a calendar day. `Date.make?` is the validating constructor. -/
structure Date where
  year : Nat
  month : Nat
  day : Nat
  deriving Repr, BEq, DecidableEq

instance : Inhabited Date :=
  ⟨⟨1970, 1, 1⟩⟩

namespace Date

def isLeapYear (year : Nat) : Bool :=
  (year % 4 == 0 && year % 100 != 0) || year % 400 == 0

def daysInMonth (year month : Nat) : Nat :=
  match month with
  | 2 => if isLeapYear year then 29 else 28
  | 4 | 6 | 9 | 11 => 30
  | _ => 31

/-- Smart constructor: rejects days that are not on the calendar. -/
def make? (year month day : Nat) : Option Date :=
  if 1 ≤ month && month ≤ 12 && 1 ≤ day && day ≤ daysInMonth year month then some ⟨year, month, day⟩
  else none

/-- The following day. -/
def next (d : Date) : Date :=
  if d.day < daysInMonth d.year d.month then { d with day := d.day + 1 }
  else if d.month < 12 then ⟨d.year, d.month + 1, 1⟩ else ⟨d.year + 1, 1, 1⟩

/-- The preceding day. -/
def prev (d : Date) : Date :=
  if d.day > 1 then { d with day := d.day - 1 }
  else
    if d.month > 1 then ⟨d.year, d.month - 1, daysInMonth d.year (d.month - 1)⟩
    else ⟨d.year - 1, 12, 31⟩

/-- Which way along the calendar: towards the past or towards the future. -/
inductive Course where
  | earlier
  | later
  deriving Repr, BEq, DecidableEq

/-- The neighbouring day in the given direction. -/
def step (d : Date) : Course → Date
  | .earlier => d.prev
  | .later => d.next

/-- Chronological sort key. -/
def toNat (d : Date) : Nat :=
  d.year * 10000 + d.month * 100 + d.day

/-- Day of the week, `0` = Sunday (Sakamoto's method). -/
def weekday (d : Date) : Nat :=
  let offsets := [0, 3, 2, 5, 0, 3, 5, 1, 4, 6, 2, 4]
  let y := if d.month < 3 then d.year - 1 else d.year
  (y + y / 4 - y / 100 + y / 400 + offsets.getD (d.month - 1) 0 + d.day) % 7

def weekdayName (d : Date) : String :=
  ["Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"].getD d.weekday "Sun"

private def monthNames : List String :=
  ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

private def ordinalSuffix (day : Nat) : String :=
  if day % 100 / 10 == 1 then "th"
  else
    match day % 10 with
    | 1 => "st"
    | 2 => "nd"
    | 3 => "rd"
    | _ => "th"

/-- `Dec`: the abbreviated name of the date's month. -/
def monthName (d : Date) : String :=
  monthNames.getD (d.month - 1) "Jan"

/-- The days of a month as calendar weeks starting on Sunday. Every week has seven cells;
`none` fills the cells before the 1st and after the last day. -/
def monthWeeks (year month : Nat) : List (List (Option Date)) :=
  let lead := (Date.mk year month 1).weekday
  let days := daysInMonth year month
  let cells : List (Option Date) :=
    List.replicate lead none ++ (List.range days).map (fun i => some ⟨year, month, i + 1⟩) ++
      List.replicate 6 none
  (List.range ((lead + days + 6) / 7)).map fun week => (cells.drop (week * 7)).take 7

/-- Year, month and day as zero-padded numbers joined by `separator`. -/
private def numeric (separator : String) (d : Date) : String :=
  separator.intercalate [Text.padNat 4 d.year, Text.padNat 2 d.month, Text.padNat 2 d.day]

/-- `2026-12-03` -/
def iso (d : Date) : String :=
  d.numeric "-"

/-- `2026_12_03`: the stem of a Logseq journal file name. -/
def fileStem (d : Date) : String :=
  d.numeric "_"

/-- `Dec 3rd, 2026`: the Logseq journal page title. -/
def title (d : Date) : String :=
  s!"{monthNames.getD (d.month - 1) "Jan"} {d.day}{ordinalSuffix d.day}, {d.year}"

/-- Whether two dates have the same `title`, decided without building either string.
The month only counts through the name it is shown with, exactly as in `title`. -/
def sameTitle (a b : Date) : Bool :=
  let slot (month : Nat) : Nat := if month - 1 < 12 then month - 1 else 0
  a.day == b.day && a.year == b.year && slot a.month == slot b.month

/-- `<2026-12-03 Thu>`: an Org active timestamp. -/
def stamp (d : Date) : String :=
  s!"<{d.iso} {d.weekdayName}>"

private def ofParts? (parts : List String) : Option Date :=
  match parts with
  | [y, m, d] => do
    make? (← y.toNat?) (← m.toNat?) (← d.toNat?)
  | _ => none

def ofIso? (raw : String) : Option Date :=
  let trimmed := raw.trimAscii
  if trimmed.utf8ByteSize < 5 || !trimmed.contains '-' then none
  else ofParts? (trimmed.toString.splitOn "-")

def ofFileStem? (raw : String) : Option Date :=
  if raw.utf8ByteSize < 5 || !raw.contains '_' then none else ofParts? (raw.splitOn "_")

/-- Parse a journal page title such as `Dec 3rd, 2026`. -/
def ofTitle? (raw : String) : Option Date :=
  let trimmed := raw.trimAscii
  -- A journal title has at least 10 bytes ("Jan 1, 2026") and a space after the 3-letter month.
  if trimmed.utf8ByteSize < 10 || !trimmed.contains ' ' then none
  else
    match trimmed.toString.splitOn " " with
    | [mon, dayToken, year] => do
      let monthIdx ← monthNames.findIdx? fun name => name.toSlice.eqIgnoreAsciiCase mon.toSlice
      let day ← (String.ofList (dayToken.toList.takeWhile Char.isDigit)).toNat?
      make? (← year.toNat?) (monthIdx + 1) day
    | _ => none

/-- Read a date typed by the user: `today`, `tomorrow`, `yesterday`, `+N` days,
an ISO date, or a journal title. -/
def resolve? (today : Date) (raw : String) : Option Date :=
  let text := raw.trimAscii.toString.toLower
  match text with
  | "today" | "" => some today
  | "tomorrow" => some today.next
  | "yesterday" => some today.prev
  | _ =>
    match text.toList with
    | '+' :: digits =>
      (String.ofList digits).toNat?.map fun n =>
        (List.range (min n 36600)).foldl (fun d _ => d.next) today
    | _ => (ofIso? text).orElse fun _ => ofTitle? text

end Date

end JournalDomain
