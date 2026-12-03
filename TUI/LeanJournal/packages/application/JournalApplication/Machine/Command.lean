import JournalApplication.Machine.Keymap
import JournalDomain

namespace JournalApplication

open JournalDomain

/-- A parsed `:` / `M-x` command line. -/
inductive Command where
  | cancel
  | quit
  | useKeymap (keymap : Keymap)
  | toggleKeymap
  | help
  | clearDone
  | undo
  | redo
  | toggle
  | delete
  | paste
  | edit
  /-- `add` alone opens the prompt; `add <title>` adds the task directly. -/
  | add (title : Option TaskTitle)
  | unknown (raw : String)
  deriving Repr, BEq, DecidableEq

namespace Command

/-- The argument after `keyword ` (matched case-insensitively), in its original casing. -/
private def argument? (raw lower keyword : String) : Option String :=
  let pre := keyword ++ " "
  if lower.startsWith pre then some (String.ofList (raw.toList.drop pre.length)) else none

/-- Pure parser from command text to a `Command`. Accepts Helix and Emacs spellings. -/
def parse (input : String) : Command :=
  let raw := input.trimAscii.toString
  let lower := raw.toLower
  match lower with
  | "" => .cancel
  | "q" | "q!" | "quit" | "wq" | "exit" | "save-buffers-kill-terminal" => .quit
  | "helix" | "hx" | "helix-mode" | "keymap helix" | "keymap hx" | "keymap-helix" =>
    .useKeymap .helix
  | "emacs" | "em" | "emacs-mode" | "keymap emacs" | "keymap em" | "keymap-emacs" =>
    .useKeymap .emacs
  | "toggle-keymap" | "keymap" => .toggleKeymap
  | "help" | "?" => .help
  | "clear-done" | "prune" => .clearDone
  | "undo" => .undo
  | "redo" => .redo
  | "toggle" | "toggle-task" | "org-todo" => .toggle
  | "delete" | "del" | "kill-task" | "kill-line" => .delete
  | "yank" | "paste" => .paste
  | "add" | "add-task" | "open-line" => .add none
  | "edit" | "edit-task" => .edit
  | _ =>
    match (argument? raw lower "add-task").orElse fun _ => argument? raw lower "add" with
    | some title => .add (TaskTitle.parse? title)
    | none => .unknown raw

end Command

end JournalApplication
