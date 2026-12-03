namespace JournalApplication

/-- Data: a single line of text with a cursor, modelled as a zipper.
The cursor sits between `before` and `after`, so an out-of-bounds cursor is unrepresentable. -/
structure LineBuffer where
  before : List Char := []
  after : List Char := []
  deriving Repr, BEq, DecidableEq, Inhabited

namespace LineBuffer

def empty : LineBuffer :=
  {}

/-- Load `text` with the cursor at its end. -/
def ofString (text : String) : LineBuffer :=
  { before := text.toList }

/-- Load `text` with the cursor at its start. -/
def atStart (text : String) : LineBuffer :=
  { after := text.toList }

def toString (b : LineBuffer) : String :=
  String.ofList (b.before ++ b.after)

def length (b : LineBuffer) : Nat :=
  b.before.length + b.after.length

/-- Cursor position as a character offset; always within `[0, length]`. -/
def cursor (b : LineBuffer) : Nat :=
  b.before.length

theorem cursor_le_length (b : LineBuffer) : b.cursor ≤ b.length :=
  Nat.le_add_right _ _

def insertChar (b : LineBuffer) (c : Char) : LineBuffer :=
  { b with before := b.before ++ [c] }

/-- Insert `text` at the cursor, clipped so the buffer never exceeds `limit` characters. -/
def insertText (b : LineBuffer) (text : String) (limit : Nat) : LineBuffer :=
  let budget := limit - min limit b.length
  { b with before := b.before ++ text.toList.take budget }

def deleteBackward (b : LineBuffer) : LineBuffer :=
  { b with before := b.before.dropLast }

def deleteForward (b : LineBuffer) : LineBuffer :=
  { b with after := b.after.drop 1 }

/-- Move the cursor to character offset `pos` within `before` (no-op past the cursor). -/
private def retreatTo (b : LineBuffer) (pos : Nat) : LineBuffer :=
  { before := b.before.take pos, after := b.before.drop pos ++ b.after }

/-- Move the cursor forward over the next `count` characters. -/
private def advanceBy (b : LineBuffer) (count : Nat) : LineBuffer :=
  { before := b.before ++ b.after.take count, after := b.after.drop count }

def moveLeft (b : LineBuffer) : LineBuffer :=
  b.retreatTo (b.cursor - 1)

def moveRight (b : LineBuffer) : LineBuffer :=
  b.advanceBy 1

def moveHome (b : LineBuffer) : LineBuffer :=
  b.retreatTo 0

def moveEnd (b : LineBuffer) : LineBuffer :=
  b.advanceBy b.after.length

private def isWordChar (c : Char) : Bool :=
  c.isAlphanum || c == '_'

/-- Skip leading separators, then one word. -/
private def skipWord (chars : List Char) : List Char :=
  (chars.dropWhile fun c => !isWordChar c).dropWhile isWordChar

/-- Offset where the word before the cursor starts. -/
private def wordStart (b : LineBuffer) : Nat :=
  (skipWord b.before.reverse).length

/-- Number of characters from the cursor to the end of the next word. -/
private def wordSpan (b : LineBuffer) : Nat :=
  b.after.length - (skipWord b.after).length

def moveWordBackward (b : LineBuffer) : LineBuffer :=
  b.retreatTo b.wordStart

def moveWordForward (b : LineBuffer) : LineBuffer :=
  b.advanceBy b.wordSpan

/-- Delete the word before the cursor; returns the buffer and the killed text. -/
def killWordBackward (b : LineBuffer) : LineBuffer × String :=
  let pos := b.wordStart
  ({ b with before := b.before.take pos }, String.ofList (b.before.drop pos))

/-- Delete the word after the cursor; returns the buffer and the killed text. -/
def killWordForward (b : LineBuffer) : LineBuffer × String :=
  let count := b.wordSpan
  ({ b with after := b.after.drop count }, String.ofList (b.after.take count))

def killToEnd (b : LineBuffer) : LineBuffer × String :=
  ({ b with after := [] }, String.ofList b.after)

def killToStart (b : LineBuffer) : LineBuffer × String :=
  ({ b with before := [] }, String.ofList b.before)

end LineBuffer

end JournalApplication
