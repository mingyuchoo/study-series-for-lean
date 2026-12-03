import JournalDomain.Text

/-! Page references inside Org text: `[[Page]]`, `[[Page][label]]` and `#tag`. -/

namespace JournalDomain

/-- A run of inline text: plain, or a reference to the page named `target`. -/
inductive Segment where
  | plain (text : String)
  | ref (text : String) (target : String)
  deriving Repr, BEq, DecidableEq

namespace Link

/-- Split `chars` at the first `]]`: the link content and what follows the brackets. -/
private def splitLink : List Char → List Char → Option (List Char × List Char)
  | [], _ => none
  | ']' :: ']' :: rest, acc => some (acc.reverse, rest)
  | c :: rest, acc => splitLink rest (c :: acc)

/-- The link target: the part before `][`, when a label is present. -/
private def targetOf (content : List Char) : String :=
  match Text.findSub content "][".toList with
  | some idx => String.ofList (content.take idx)
  | none => String.ofList content

/-- Targets that point outside the graph rather than at a page. -/
private def isExternal (target : String) : Bool :=
  Text.isInfix target "://" ||
    ["file:", "id:", "mailto:", "attachment:"].any (Text.hasPrefix target)

private def isTagChar (c : Char) : Bool :=
  !c.isWhitespace && !",.;:!?()[]\"'#".toList.contains c

private def flush (pending : List Char) (out : Array Segment) : Array Segment :=
  if pending.isEmpty then out else out.push (.plain (String.ofList pending.reverse))

private def scan (fuel : Nat) (chars : List Char) (boundary : Bool) (pending : List Char)
    (out : Array Segment) : Array Segment :=
  match fuel, chars with
  | 0, _ | _, [] => flush pending out
  | fuel + 1, '[' :: '[' :: rest =>
    match splitLink rest [] with
    | some (content, after) =>
      let target := Text.trim (targetOf content)
      if target.isEmpty || isExternal target then scan fuel rest false ('[' :: '[' :: pending) out
      else
        scan fuel after false []
          ((flush pending out).push
            (.ref (String.ofList ('[' :: '[' :: content ++ [']', ']'])) target))
    | none => scan fuel rest false ('[' :: '[' :: pending) out
  | fuel + 1, '#' :: rest =>
    let tag := rest.takeWhile isTagChar
    if boundary && !tag.isEmpty && tag.head? != some '+' then
      scan fuel (rest.drop tag.length) false []
        ((flush pending out).push (.ref (String.ofList ('#' :: tag)) (String.ofList tag)))
    else scan fuel rest false ('#' :: pending) out
  | fuel + 1, c :: rest => scan fuel rest (c.isWhitespace || c == '(') (c :: pending) out

/-- Break inline text into plain runs and page references. -/
def segments (text : String) : List Segment :=
  (scan (text.length + 1) text.toList true [] #[]).toList

/-- Names of the pages `text` refers to, without duplicates (ignoring case). -/
def refs (text : String) : List String :=
  (segments text).foldl
    (fun acc segment =>
      match segment with
      | .ref _ target => if acc.any (·.toLower == target.toLower) then acc else acc ++ [target]
      | .plain _ => acc)
    []

end Link

end JournalDomain
