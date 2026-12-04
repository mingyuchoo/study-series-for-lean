namespace JournalApplication

/-- Data: a single line of text with a cursor, modelled as a true zipper.
`beforeRev` holds the characters to the left of the cursor in reverse order (nearest to the
cursor first), so single-character edits and cursor steps run in `O(1)` while an
out-of-bounds cursor remains unrepresentable. -/
structure LineBuffer where
  beforeRev : List Char := []
  after : List Char := []
  deriving Repr, BEq, DecidableEq, Inhabited

namespace LineBuffer

def empty : LineBuffer :=
  {}

/-- Load `text` with the cursor at its end. -/
def ofString (text : String) : LineBuffer :=
  { beforeRev := text.toList.reverse }

/-- Load `text` with the cursor at its start. -/
def atStart (text : String) : LineBuffer :=
  { after := text.toList }

/-- Characters before the cursor, in reading order. -/
def before (b : LineBuffer) : List Char :=
  b.beforeRev.reverse

def toString (b : LineBuffer) : String :=
  String.ofList (b.beforeRev.reverseAux b.after)

def length (b : LineBuffer) : Nat :=
  b.beforeRev.length + b.after.length

/-- Cursor position as a character offset; always within `[0, length]`. -/
def cursor (b : LineBuffer) : Nat :=
  b.beforeRev.length

theorem cursor_le_length (b : LineBuffer) : b.cursor ≤ b.length :=
  Nat.le_add_right _ _

def insertChar (b : LineBuffer) (c : Char) : LineBuffer :=
  { b with beforeRev := c :: b.beforeRev }

/-- Insert `text` at the cursor, clipped so the buffer never exceeds `limit` characters. -/
def insertText (b : LineBuffer) (text : String) (limit : Nat) : LineBuffer :=
  let budget := limit - min limit b.length
  { b with beforeRev := (text.toList.take budget).reverseAux b.beforeRev }

def deleteBackward (b : LineBuffer) : LineBuffer :=
  { b with beforeRev := b.beforeRev.drop 1 }

def deleteForward (b : LineBuffer) : LineBuffer :=
  { b with after := b.after.drop 1 }

def moveLeft (b : LineBuffer) : LineBuffer :=
  match b.beforeRev with
  | [] => b
  | c :: rest => { beforeRev := rest, after := c :: b.after }

def moveRight (b : LineBuffer) : LineBuffer :=
  match b.after with
  | [] => b
  | c :: rest => { beforeRev := c :: b.beforeRev, after := rest }

def moveHome (b : LineBuffer) : LineBuffer :=
  { beforeRev := [], after := b.beforeRev.reverseAux b.after }

def moveEnd (b : LineBuffer) : LineBuffer :=
  { beforeRev := b.after.reverseAux b.beforeRev, after := [] }

/-- Moving the cursor never changes the text. -/
theorem toString_moveLeft (b : LineBuffer) : b.moveLeft.toString = b.toString := by
  cases b with
  | mk beforeRev after => cases beforeRev <;> rfl

theorem toString_moveRight (b : LineBuffer) : b.moveRight.toString = b.toString := by
  cases b with
  | mk beforeRev after => cases after <;> rfl

theorem toString_moveHome (b : LineBuffer) : b.moveHome.toString = b.toString :=
  rfl

theorem toString_moveEnd (b : LineBuffer) : b.moveEnd.toString = b.toString := by
  simp [moveEnd, toString, List.reverseAux_eq]

/-- Typing a character makes the text exactly one character longer. -/
theorem length_insertChar (b : LineBuffer) (c : Char) : (b.insertChar c).length = b.length + 1 := by
  simp [insertChar, length]
  omega

/-- Deleting never makes the text longer. -/
theorem length_deleteBackward_le (b : LineBuffer) : b.deleteBackward.length ≤ b.length := by
  simp [deleteBackward, length]

theorem length_deleteForward_le (b : LineBuffer) : b.deleteForward.length ≤ b.length := by
  simp [deleteForward, length]

private def isWordChar (c : Char) : Bool :=
  c.isAlphanum || c == '_'

/-- Split leading separators followed by one word off `chars`: returns `(takenRev, remaining)`. -/
private def splitWordRev (chars : List Char) : List Char × List Char :=
  let (sepsRev, afterSeps) := takeWhileRev (fun c => !isWordChar c) chars []
  takeWhileRev isWordChar afterSeps sepsRev
where takeWhileRev (p : Char → Bool) : List Char → List Char → List Char × List Char
    | [], acc => (acc, [])
    | c :: rest, acc => if p c then takeWhileRev p rest (c :: acc) else (acc, c :: rest)

def moveWordBackward (b : LineBuffer) : LineBuffer :=
  let (moved, rest) := splitWordRev b.beforeRev
  -- `moved` is already in forward order (reversed from `beforeRev`).
  { beforeRev := rest, after := moved ++ b.after }

def moveWordForward (b : LineBuffer) : LineBuffer :=
  let (movedRev, rest) := splitWordRev b.after
  { beforeRev := movedRev ++ b.beforeRev, after := rest }

/-- Delete the word before the cursor; returns the buffer and the killed text. -/
def killWordBackward (b : LineBuffer) : LineBuffer × String :=
  let (killed, rest) := splitWordRev b.beforeRev
  ({ b with beforeRev := rest }, String.ofList killed)

/-- Delete the word after the cursor; returns the buffer and the killed text. -/
def killWordForward (b : LineBuffer) : LineBuffer × String :=
  let (killedRev, rest) := splitWordRev b.after
  ({ b with after := rest }, String.ofList killedRev.reverse)

def killToEnd (b : LineBuffer) : LineBuffer × String :=
  ({ b with after := [] }, String.ofList b.after)

def killToStart (b : LineBuffer) : LineBuffer × String :=
  ({ b with beforeRev := [] }, String.ofList b.beforeRev.reverse)

end LineBuffer

end JournalApplication
