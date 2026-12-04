import JournalApplication.Machine.Keymap
import JournalDomain

namespace JournalApplication

open JournalDomain

/-- A parsed `:` / `M-x` command line. -/
inductive Command where
  | cancel
  | quit
  | forceQuit
  | write
  | writeAll
  | writeQuit
  | reload
  | useKeymap (keymap : Keymap)
  | toggleKeymap
  /-- The argument is a language as typed (`en`, `ko`, …); none switches to the other one. -/
  | language (name : String)
  /-- The argument is a theme as typed (`system`, `light`, `dark`); none picks the next one. -/
  | theme (name : String)
  | help
  | undo
  | redo
  | cycle
  | delete
  | paste
  | edit
  | indent
  | outdent
  | fold
  /-- `add` alone starts a new block; `add <text>` adds it directly. -/
  | add (text : Option String)
  | today
  /-- Turn the journal feed on or off. -/
  | feed
  /-- Show or hide the month calendar. -/
  | calendar
  | journalStep (course : Date.Course)
  | back
  /-- `page` alone lists the pages; `page <name>` opens (or creates) one. -/
  | page (name : Option String)
  | search (query : String)
  | backlinks
  | agenda
  | follow
  /-- Copy a `((reference))` to the selected block. -/
  | copyRef
  /-- List the blocks that refer to the selected block. -/
  | blockRefs
  /-- The argument is a date as typed (`2026-12-24`, `today`, `+3`, `none`, …). -/
  | plan (kind : Planning) (date : String)
  | unknown (raw : String)
  deriving Repr, BEq, DecidableEq

namespace Command

private def optional (arg : String) : Option String :=
  if arg.isEmpty then none else some arg

/-- Pure parser from command text to a `Command`: the first word (matched
case-insensitively) selects the command, the rest is its argument in original casing.
Accepts Helix and Emacs spellings. -/
def parse (input : String) : Command :=
  let raw := input.trimAscii.toString
  let chars := raw.toList
  let word := (String.ofList (chars.takeWhile (· != ' '))).toLower
  let arg := (String.ofList (chars.dropWhile (· != ' '))).trimAscii.toString
  match word with
  | "" => .cancel
  | "q" | "quit" | "exit" | "save-buffers-kill-terminal" => .quit
  | "q!" | "quit!" => .forceQuit
  | "w" | "write" | "save" | "save-buffer" => .write
  | "wa" | "write-all" | "save-all" | "save-some-buffers" => .writeAll
  | "wq" | "x" | "wqa" | "xa" => .writeQuit
  | "reload" | "revert" | "revert-buffer" => .reload
  | "helix" | "hx" | "helix-mode" | "keymap-helix" => .useKeymap .helix
  | "emacs" | "em" | "emacs-mode" | "keymap-emacs" => .useKeymap .emacs
  | "keymap" | "toggle-keymap" => ((Keymap.parse? arg).map useKeymap).getD .toggleKeymap
  | "lang" | "language" | "언어" => .language arg
  | "theme" | "테마" => .theme arg
  | "help" | "?" => .help
  | "undo" => .undo
  | "redo" => .redo
  | "todo" | "toggle" | "org-todo" => .cycle
  | "delete" | "del" | "kill" | "kill-line" => .delete
  | "yank" | "paste" => .paste
  | "edit" => .edit
  | "indent" | "demote" => .indent
  | "outdent" | "promote" => .outdent
  | "fold" | "org-cycle" => .fold
  | "add" | "new" | "open-line" => .add (optional arg)
  | "today" | "journal" => .today
  | "feed" | "journals" => .feed
  | "calendar" | "cal" => .calendar
  | "next" | "tomorrow" => .journalStep .later
  | "prev" | "previous" | "yesterday" => .journalStep .earlier
  | "back" => .back
  | "page" | "open" | "goto" | "e" | "find-file" => .page (optional arg)
  | "pages" | "ls" | "buffers" | "list-buffers" => .page none
  | "search" | "grep" | "find" | "s" | "isearch" => .search arg
  | "backlinks" | "refs" => .backlinks
  | "agenda" | "todos" | "org-agenda" => .agenda
  | "follow" | "org-open-at-point" => .follow
  | "ref" | "copy-ref" | "org-store-link" => .copyRef
  | "block-refs" | "references" => .blockRefs
  | "schedule" | "sched" | "org-schedule" => .plan .scheduled arg
  | "deadline" | "org-deadline" => .plan .deadline arg
  | _ => .unknown raw

end Command

end JournalApplication
