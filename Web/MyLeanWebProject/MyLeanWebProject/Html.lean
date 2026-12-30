import MyLeanWebProject.App

namespace MyLeanWebProject.Html

open MyLeanWebProject.App

/-- Escape text so it is safe inside HTML content and quoted attributes. -/
def escape (s : String) : String :=
  s.foldl (init := "") fun acc c =>
    match c with
    | '&' => acc ++ "&amp;"
    | '<' => acc ++ "&lt;"
    | '>' => acc ++ "&gt;"
    | '"' => acc ++ "&quot;"
    | '\'' => acc ++ "&#39;"
    | _ => acc.push c

/-- A character that cannot open a tag or terminate a quoted attribute. -/
def SafeChar (c : Char) : Prop :=
  c ≠ '<' ∧ c ≠ '>' ∧ c ≠ '"' ∧ c ≠ '\''

/-- Escaped text never contains a character that could break out of its HTML context. -/
theorem escape_safe (s : String) : ∀ c ∈ (escape s).toList, SafeChar c := by
  unfold escape
  rw [String.foldl_eq_foldl_toList]
  generalize hAcc : "" = acc
  have h : ∀ c ∈ acc.toList, SafeChar c := by simp [← hAcc]
  clear hAcc
  induction s.toList generalizing acc with
  | nil => simpa using h
  | cons x xs ih =>
    rw [List.foldl_cons]
    apply ih
    intro c hc
    split at hc
    case h_6 =>
      simp only [String.toList_push, List.mem_append, List.mem_singleton] at hc
      rcases hc with hc | rfl
      · exact h c hc
      · refine ⟨?_, ?_, ?_, ?_⟩ <;> (intro e; simp_all)
    all_goals
      simp only [String.toList_append, List.mem_append] at hc
      rcases hc with hc | hc
      · exact h c hc
      · simp at hc
        rcases hc with rfl | rfl | rfl | rfl | rfl | rfl <;> simp [SafeChar]

private def style : String :=
  "body{font-family:system-ui,sans-serif;max-width:40rem;margin:2rem auto;padding:0 1rem;" ++
    "color-scheme:light dark}" ++
    "ul{list-style:none;padding:0}" ++
    "li{display:flex;gap:.75rem;align-items:center;padding:.4rem 0}" ++
    "li span{flex:1;overflow-wrap:anywhere}" ++
    ".done span{text-decoration:line-through;opacity:.6}" ++
    ".add{display:flex;gap:.5rem}.add input{flex:1}" ++
    "button,input{font:inherit;padding:.25rem .6rem}"

private def renderItem (item : TaskItem) : String :=
  let title := escape item.title.val
  let cls := if item.done then " class=\"done\"" else ""
  let mark := if item.done then "☑" else "☐"
  let action := if item.done then "Reopen" else "Complete"
  s!"<li{cls}>" ++ s!"<form method=\"post\" action=\"/tasks/{item.id}/toggle\">" ++
    s!"<button aria-label=\"{action}: {title}\">{mark}</button></form>" ++
    s!"<span>{title}</span>" ++
    s!"<form method=\"post\" action=\"/tasks/{item.id}/delete\">" ++
    s!"<button aria-label=\"Delete: {title}\">Delete</button></form>" ++
    "</li>\n"

/-- Render the whole page for the current state (TEA View). -/
def renderPage (s : AppState) : String :=
  let items :=
    if s.items.isEmpty then "<p>No tasks yet. Add one above.</p>\n"
    else "<ul>\n" ++ String.join (s.items.map renderItem) ++ "</ul>\n"
  "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n" ++
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n" ++
    "<title>MyLeanWebProject</title>\n" ++
    s!"<style>{style}</style>\n</head>\n<body>\n" ++
    "<h1>MyLeanWebProject</h1>\n" ++
    s!"<p>{s.doneCount}/{s.items.length} done</p>\n" ++
    "<form class=\"add\" method=\"post\" action=\"/tasks\">" ++
    s!"<input name=\"title\" aria-label=\"New task\" placeholder=\"New task\" maxlength=\"{maxTitleLength}\" required>" ++
    "<button>Add</button></form>\n" ++
    items ++
    "</body>\n</html>\n"

end MyLeanWebProject.Html
