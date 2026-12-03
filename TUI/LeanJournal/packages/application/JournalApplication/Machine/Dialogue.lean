import JournalApplication.Data.Board
import JournalApplication.Data.LineBuffer
import JournalApplication.Machine.Keymap

namespace JournalApplication

/-- Where the block under edit came from. -/
inductive BlockEdit where
  /-- The block was created for this edit; left blank, it is thrown away again. -/
  | fresh
  /-- The block was already on the page. -/
  | existing
  deriving Repr, BEq, DecidableEq

/-- What the text being typed is for. A block is edited in place: `origin` is the board
as it was before the edit began (restored on cancel, checkpointed on save). -/
inductive PromptPurpose where
  | block (origin : Board) (edit : BlockEdit)
  | command
  deriving Repr, BEq, DecidableEq

/-- An open prompt: its purpose and the draft typed so far. -/
structure Prompt where
  purpose : PromptPurpose
  draft : LineBuffer := {}
  deriving Repr, BEq, DecidableEq

/-- Whether the prompt edits a block in place (rather than a command line at the bottom). -/
def Prompt.isInline (prompt : Prompt) : Bool :=
  match prompt.purpose with
  | .block _ _ => true
  | .command => false

/-- Helix leader key awaiting its second key. -/
inductive HelixPending where
  | idle
  | goto
  | space
  deriving Repr, BEq, DecidableEq

/-- States of the Helix keymap. -/
inductive HelixMode where
  | normal (pending : HelixPending)
  | prompt (prompt : Prompt)
  /-- The help overlay, scrolled down by `scroll` rows. -/
  | help (scroll : Nat)
  deriving Repr, BEq, DecidableEq

/-- Emacs prefix key awaiting the rest of its chord. -/
inductive EmacsPrefix where
  | idle
  | ctrlX
  | ctrlC
  | esc
  deriving Repr, BEq, DecidableEq

/-- Prefix key awaiting its next key inside the Emacs minibuffer. Only `ESC` (Meta) is a
prefix there, so `C-x` or `C-c` pending over a draft cannot be constructed. -/
inductive MinibufferPrefix where
  | idle
  | esc
  deriving Repr, BEq, DecidableEq

/-- States of the Emacs keymap. -/
inductive EmacsMode where
  | list (pending : EmacsPrefix)
  | minibuffer (prompt : Prompt) (pending : MinibufferPrefix)
  /-- The help overlay, scrolled down by `scroll` rows. -/
  | help (scroll : Nat)
  deriving Repr, BEq, DecidableEq

/-- The interaction state machine. The active keymap is the outer constructor, so
combinations such as "Helix goto pending under Emacs" or "a draft outside a prompt"
cannot be constructed. -/
inductive Dialogue where
  | helix (mode : HelixMode)
  | emacs (mode : EmacsMode)
  deriving Repr, BEq, DecidableEq

namespace Dialogue

def keymap : Dialogue → Keymap
  | .helix _ => .helix
  | .emacs _ => .emacs

/-- The resting state of a keymap: browsing the outline with no chord pending. -/
def browsing : Keymap → Dialogue
  | .helix => .helix (.normal .idle)
  | .emacs => .emacs (.list .idle)

/-- A keymap's prompt state holding `prompt`. -/
def prompting (keymap : Keymap) (prompt : Prompt) : Dialogue :=
  match keymap with
  | .helix => .helix (.prompt prompt)
  | .emacs => .emacs (.minibuffer prompt .idle)

/-- A keymap's help overlay state, scrolled down by `scroll` rows. -/
def helping (keymap : Keymap) (scroll : Nat := 0) : Dialogue :=
  match keymap with
  | .helix => .helix (.help scroll)
  | .emacs => .emacs (.help scroll)

/-- How far the help overlay is scrolled, if it is open. -/
def helpScroll? : Dialogue → Option Nat
  | .helix (.help scroll) | .emacs (.help scroll) => some scroll
  | _ => none

/-- The open prompt, if the dialogue is in a prompt state. -/
def prompt? : Dialogue → Option Prompt
  | .helix (.prompt prompt) | .emacs (.minibuffer prompt _) => some prompt
  | _ => none

def isHelp : Dialogue → Bool
  | .helix (.help _) | .emacs (.help _) => true
  | _ => false

def isBrowsing : Dialogue → Bool
  | .helix (.normal _) | .emacs (.list _) => true
  | _ => false

/-- Whether a multi-key chord is waiting for its next key. -/
def isChordPending : Dialogue → Bool
  | .helix (.normal .idle) | .emacs (.list .idle) => false
  | .helix (.normal _) | .emacs (.list _) => true
  | .emacs (.minibuffer _ .esc) => true
  | _ => false

/-- Move to the other keymap: help stays open (back at its top, as the two references
differ in length), anything else returns to browsing. -/
def withKeymap (d : Dialogue) (keymap : Keymap) : Dialogue :=
  if d.isHelp then helping keymap else browsing keymap

end Dialogue

end JournalApplication
