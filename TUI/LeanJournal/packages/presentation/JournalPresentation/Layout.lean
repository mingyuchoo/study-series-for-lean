namespace JournalPresentation

/-- Repeat a string `n` times. -/
def repeatStr (s : String) (n : Nat) : String :=
  Id.run do
    let mut acc := ""
    for _ in [0:n] do
      acc := acc ++ s
    return acc

/-- Truncate a plain string to at most `maxWidth` characters, appending `…` when clipped. -/
def truncate (s : String) (maxWidth : Nat) : String :=
  if maxWidth == 0 then ""
  else
    if s.length ≤ maxWidth then s
    else if maxWidth == 1 then "…" else String.ofList (s.toList.take (maxWidth - 1)) ++ "…"

/-- Pad a plain string on the right with spaces to exact width `width` (truncating if longer). -/
def fitWidth (s : String) (width : Nat) : String :=
  let clipped := truncate s width
  let pad := width - clipped.length
  clipped ++ repeatStr " " pad

end JournalPresentation
