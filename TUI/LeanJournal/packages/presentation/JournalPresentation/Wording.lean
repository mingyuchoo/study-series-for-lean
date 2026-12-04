import JournalPresentation.Wording.English
import JournalPresentation.Wording.Korean

/-! The words of the user interface: every `Notice` and `Report` the application can
produce, the key reference and the labels of the screen, in the language the user chose.
Each language spells the same vocabulary out in a module of its own; this one picks. -/

namespace JournalPresentation.Wording

open JournalApplication JournalDomain

/-- What stands in for a block that has no text. -/
def emptyBlock : Language → String
  | .english => English.emptyBlock
  | .korean => Korean.emptyBlock

/-- What a block reference is shown as, given the text of the block it refers to. -/
def refText (language : Language) (text : String) : String :=
  if text.trimAscii.isEmpty then emptyBlock language else text

/-- The outcome of an outline edit, in words. -/
def report : Language → Report → String
  | .english => English.report
  | .korean => Korean.report

/-- The title of a result list. -/
def listing : Language → Listing → String
  | .english => English.listing
  | .korean => Korean.listing

/-- One line of a result list. -/
def hit : Language → Hit → String
  | .english => English.hit
  | .korean => Korean.hit

/-- A notice in words, as shown on the status line under `keymap`. -/
def notice : Language → Keymap → Notice → String
  | .english => English.notice
  | .korean => Korean.notice

/-- The topics of a keymap's key reference. Every language has the same number of rows
for a keymap, so that the help overlay scrolls alike in each. -/
def helpSections : Language → Keymap → List HelpSection
  | .english => English.helpSections
  | .korean => Korean.helpSections

/-- The first row of a keymap's reference. -/
def helpTitle : Language → Keymap → String
  | .english => English.helpTitle
  | .korean => Korean.helpTitle

/-- What an empty page shows in place of its blocks. -/
def emptyHint : Language → Keymap → String
  | .english => English.emptyHint
  | .korean => Korean.emptyHint

/-- What a day of the journal feed without blocks shows. -/
def noBlocks : Language → String
  | .english => English.noBlocks
  | .korean => Korean.noBlocks

/-- The keys listed at the bottom of the screen. -/
def bar : Language → Bar → String
  | .english => English.bar
  | .korean => Korean.bar

/-- A day as the journal feed names it. -/
def day : Language → Date → String
  | .english => English.day
  | .korean => Korean.day

/-- The month a calendar shows. -/
def month : Language → Date → String
  | .english => English.month
  | .korean => Korean.month

/-- The weekdays above the calendar's columns, three cells each, from Sunday. -/
def weekdays : Language → String
  | .english => English.weekdays
  | .korean => Korean.weekdays

/-- What is on the board (and how journals are laid out), for the summary bar. -/
def heading : Language → JournalLayout → PageId → String
  | .english => English.heading
  | .korean => Korean.heading

/-- The size of the page on the board and the number of pages with unsaved changes. -/
def counts : Language → (blocks openTasks unsaved : Nat) → String
  | .english => English.counts
  | .korean => Korean.counts

/-- What the status line begins with. -/
def statusLabel : Language → String
  | .english => English.statusLabel
  | .korean => Korean.statusLabel

end JournalPresentation.Wording
