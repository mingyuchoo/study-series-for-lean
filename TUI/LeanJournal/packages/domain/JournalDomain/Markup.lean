import JournalDomain.Link

/-! Org markup as it should be shown: inline emphasis, links, timestamps and the kinds of
body lines (source blocks, quotes, lists, tables, planning). Display only — nothing here
changes what is stored. Markers such as the stars of `*bold*` are left out of the result. -/

namespace JournalDomain

/-- What a run of inline text is, independent of how it will be drawn. -/
inductive Tone where
  | plain
  /-- `~code~` and the lines of a source block. -/
  | code
  /-- `=verbatim=`. -/
  | verbatim
  /-- A reference to a page of the graph. -/
  | pageRef
  /-- A reference to a block: the run's text is the block's id, for the view to resolve. -/
  | blockRef
  /-- A link that points outside the graph. -/
  | link
  | timestamp
  /-- A priority cookie such as `[#A]`. -/
  | priority
  /-- Heading tags: `:work:home:`. -/
  | tag
  /-- `SCHEDULED:`, `#+TITLE:` and the like. -/
  | keyword
  /-- The bullet or number of a list item. -/
  | bullet
  | checkOpen
  | checkDone
  /-- Table borders. -/
  | rule
  /-- Block delimiters and comments. -/
  | aux
  deriving Repr, BEq, DecidableEq

/-- A run of inline text with its emphasis. -/
structure Inline where
  text : String
  tone : Tone := .plain
  bold : Bool := false
  italic : Bool := false
  underline : Bool := false
  strike : Bool := false
  deriving Repr, BEq, DecidableEq

/-- How a body line as a whole is to be read. -/
inductive LineRole where
  | text
  | code
  | quote
  | list
  | table
  | aux
  deriving Repr, BEq, DecidableEq

/-- One body line, broken into runs (leading indentation included). -/
structure BodyLine where
  role : LineRole := .text
  spans : List Inline := []
  deriving Repr, BEq, DecidableEq

namespace Markup

private inductive Lexeme where
  | atom (text : String) (tone : Tone)
  | emph (marker : Char) (content : List Char)

private def flush (face : Inline) (pending : List Char) (out : Array Inline) : Array Inline :=
  if pending.isEmpty then out else out.push { face with text := String.ofList pending.reverse }

/-- Whether an emphasis marker may open after `prev`. -/
@[inline]
private def preOk : Option Char → Bool
  | none => true
  | some c =>
    match c with
    | '-' | '(' | '{' | '\'' | '"' => true
    | _ => c.isWhitespace

/-- Whether an emphasis marker may close before `rest`. Unlike Org, any non-ASCII
character is accepted too, so that a Korean particle may follow directly: `*굵게*는`. -/
@[inline]
private def postOk : List Char → Bool
  | [] => true
  | c :: _ =>
    if c.toNat > 127 then true
    else
      match c with
      | '-' | '.' | ',' | ';' | ':' | '!' | '?' | '\'' | ')' | '}' | '[' | '"' => true
      | _ => c.isWhitespace

/-- Split at the closing `marker`: the emphasised content and what follows it. -/
private def closeAt (marker : Char) : List Char → List Char → Option (List Char × List Char)
  | [], _ => none
  | c :: rest, acc =>
    let closes :=
      c == marker && postOk rest &&
        match acc with
        | [] => false
        | last :: _ => !last.isWhitespace
    if closes then some (acc.reverse, rest) else closeAt marker rest (c :: acc)

/-- Split at the first `close`: what precedes it and what follows. -/
private def splitAt (close : Char) : List Char → List Char → Option (List Char × List Char)
  | [], _ => none
  | c :: rest, acc => if c == close then some (acc.reverse, rest) else splitAt close rest (c :: acc)

private def splitLink : List Char → List Char → Option (List Char × List Char)
  | [], _ => none
  | ']' :: ']' :: rest, acc => some (acc.reverse, rest)
  | c :: rest, acc => splitLink rest (c :: acc)

private def isDateStart : List Char → Bool
  | y1 :: y2 :: y3 :: y4 :: '-' :: m1 :: m2 :: '-' :: d1 :: d2 :: _ =>
    [y1, y2, y3, y4, m1, m2, d1, d2].all Char.isDigit
  | _ => false

/-- The visible text and tone of the link `[[content]]`. -/
private def linkAtom (content : List Char) : String × Tone :=
  let (target, label) :=
    match Text.findSub content "][".toList with
    | some idx => (content.take idx, content.drop (idx + 2))
    | none => (content, [])
  let shown := String.ofList (if label.isEmpty then target else label)
  match Link.segments (String.ofList ('[' :: '[' :: content ++ [']', ']'])) with
  | [.ref _ _] => (shown, .pageRef)
  | _ => (shown, .link)

private def timestamp? (open_ close : Char) (rest : List Char) : Option (Lexeme × List Char) :=
  if isDateStart rest then
    (splitAt close rest []).map fun (content, after) =>
      (.atom (String.ofList (open_ :: content ++ [close])) .timestamp, after)
  else none

@[inline]
private def isEmphMarker (c : Char) : Bool :=
  match c with
  | '*' | '/' | '_' | '+' | '=' | '~' => true
  | _ => false

private def emphasis? (marker next : Char) (rest : List Char) (prev : Option Char) :
    Option (Lexeme × List Char) :=
  if !isEmphMarker marker || !preOk prev || next.isWhitespace then none
  else
    (closeAt marker (next :: rest) []).map fun (content, after) =>
      if marker == '=' then (.atom (String.ofList content) .verbatim, after)
      else
        if marker == '~' then (.atom (String.ofList content) .code, after)
        else (.emph marker content, after)

/-- Bitmask bit for each delimiter whose closing token can fail to appear in the remainder
of the line, preventing quadratic rescanning on unmatched delimiters. -/
@[inline]
private def deadBit (c : Char) : UInt16 :=
  match c with
  | '*' => 0x0008
  | '/' => 0x0010
  | '_' => 0x0020
  | '+' => 0x0040
  | '=' => 0x0080
  | '~' => 0x0100
  | _ => 0

private def deadLinkBit : UInt16 :=
  0x0001

private def deadAngleBit : UInt16 :=
  0x0002

private def deadBracketBit : UInt16 :=
  0x0004

@[inline]
private def isDead (dead bit : UInt16) : Bool :=
  (dead &&& bit) != 0

/-- The markup construct `chars` starts with, if any, what follows it, and the updated
bitmask of delimiters known to have no closing token left in the input. -/
private def lex? (chars : List Char) (prev : Option Char) (dead : UInt16) :
    Option (Lexeme × List Char) × UInt16 :=
  match chars with
  | '[' :: '[' :: rest =>
    if isDead dead deadLinkBit then (none, dead)
    else
      match splitLink rest [] with
      | some (content, after) =>
        let (shown, tone) := linkAtom content
        (some (.atom shown tone, after), dead)
      | none => (none, dead ||| deadLinkBit)
  | '[' :: '#' :: p :: ']' :: rest =>
    if p.isUpper || p.isDigit then
      (some (.atom (String.ofList ['[', '#', p, ']']) .priority, rest), dead)
    else (none, dead)
  | '(' :: '(' :: rest =>
    ((Link.blockRef? rest).map fun (id, after) => (.atom id .blockRef, after), dead)
  | '<' :: rest =>
    if isDead dead deadAngleBit || !isDateStart rest then (none, dead)
    else
      match timestamp? '<' '>' rest with
      | some hit => (some hit, dead)
      | none => (none, dead ||| deadAngleBit)
  | '[' :: rest =>
    if isDead dead deadBracketBit || !isDateStart rest then (none, dead)
    else
      match timestamp? '[' ']' rest with
      | some hit => (some hit, dead)
      | none => (none, dead ||| deadBracketBit)
  | '#' :: rest =>
    let tag := rest.takeWhile Link.isTagChar
    let boundary := prev.all fun c => c.isWhitespace || c == '('
    if boundary && !tag.isEmpty && tag.head? != some '+' then
      (some (.atom (String.ofList ('#' :: tag)) .pageRef, rest.drop tag.length), dead)
    else (none, dead)
  | marker :: next :: rest =>
    let bit := deadBit marker
    if bit == 0 || isDead dead bit || !preOk prev || next.isWhitespace then (none, dead)
    else
      match emphasis? marker next rest prev with
      | some hit => (some hit, dead)
      | none => (none, dead ||| bit)
  | _ => (none, dead)

private def emphasise (marker : Char) (face : Inline) : Inline :=
  match marker with
  | '*' => { face with bold := true }
  | '/' => { face with italic := true }
  | '_' => { face with underline := true }
  | _ => { face with strike := true }

private def scan (fuel : Nat) (chars : List Char) (prev : Option Char) (face : Inline)
    (dead : UInt16) (pending : List Char) (out : Array Inline) : Array Inline :=
  match fuel, chars with
  | 0, _ | _, [] => flush face pending out
  | fuel + 1, c :: rest =>
    match lex? (c :: rest) prev dead with
    | (some (.atom text tone, after), nextDead) =>
      scan fuel after (some 'x') face nextDead []
        ((flush face pending out).push
          { face with
            text, tone })
    | (some (.emph marker content, after), nextDead) =>
      let inner :=
        scan fuel content none (emphasise marker face) nextDead [] (flush face pending out)
      scan fuel after (some 'x') face nextDead [] inner
    | (none, nextDead) => scan fuel rest (some c) face nextDead (c :: pending) out

/-- Quick byte check: whether `text` contains any character that can start inline markup. -/
private def hasInlineTrigger (text : String) : Bool :=
  let len := text.utf8ByteSize
  Id.run do
    for i in [0:len] do
      if h : i < len then
        match Text.byteAt text i h with
        | 91 | 40 | 60 | 35 | 42 | 47 | 95 | 43 | 61 | 126 =>
          return true
        | _ =>
          pure ()
    return false

/-- Break inline text into runs, drawn on top of `face`. -/
def inline (text : String) (face : Inline := { text := "" }) : List Inline :=
  if text.isEmpty then []
  else
    if !hasInlineTrigger text then [{ face with text }]
    else (scan (text.length + 1) text.toList none face 0 [] #[]).toList

@[inline]
private def isTagWordChar (c : Char) : Bool :=
  if c.toNat > 127 then true
  else
    match c with
    | '_' | '@' | '#' | '%' | ':' => true
    | _ => c.isAlphanum

private def isTagsWord (word : List Char) : Bool :=
  word.length ≥ 3 && word.head? == some ':' && word.getLast? == some ':' && word.all isTagWordChar

/-- Split trailing heading tags (`:work:home:`) off a title. The first part keeps the
whitespace that separated them. -/
def splitTags (title : String) : String × String :=
  let len := title.utf8ByteSize
  if h : 0 < len then
    if Text.byteAt title (len - 1) (by omega) != 58 then (title, "")
    else
      let reversed := title.toList.reverse
      let word := (reversed.takeWhile (!·.isWhitespace)).reverse
      let head := (reversed.drop word.length).reverse
      if isTagsWord word && head.any (!·.isWhitespace) then (String.ofList head, String.ofList word)
      else (title, "")
  else (title, "")

/-- The runs of a heading title. -/
def title (text : String) : List Inline :=
  let (head, tags) := splitTags text
  inline head ++ (if tags.isEmpty then [] else [{ text := tags, tone := .tag }])

/-- Inline text as it reads without markup. Block references are passed through `resolve`;
one that names no block stays as written. -/
def plain (text : String) (resolve : String → Option String := fun _ => none) : String :=
  String.join
    ((title text).map fun run =>
      if run.tone == .blockRef then (resolve run.text).getD s!"(({run.text}))" else run.text)

/-! ### Body lines -/

private inductive Region where
  | none
  | code
  | quote

private def indentOf (line : String) : Nat :=
  Id.run do
    let mut pos : String.Pos.Raw := ⟨0⟩
    let mut count := 0
    while !pos.atEnd line do
      let c := pos.get line
      if c.isWhitespace then
        count := count + 1
        pos := pos.next line
      else
        break
    return count

private def lowerPrefix (text pre : String) : Bool :=
  Text.hasPrefixFoldLower text pre

private def spaces (n : Nat) : List Inline :=
  if n == 0 then [] else [{ text := "".pushn ' ' n }]

private def planningKeywords : List String :=
  ["SCHEDULED:", "DEADLINE:", "CLOSED:"]

/-- A planning line: its keywords picked out, the rest read as inline text. -/
private def planning (text : String) : List Inline :=
  Id.run do
    let mut out : Array Inline := #[]
    let mut pending : Array String := #[]
    for word in text.splitOn " " do
      if word == "SCHEDULED:" || word == "DEADLINE:" || word == "CLOSED:" then
        if !pending.isEmpty then
          for run in inline (String.intercalate " " pending.toList ++ " ") do
            out := out.push run
        out := out.push { text := word, tone := .keyword }
        pending := #[""]
      else
        pending := pending.push word
    if !pending.isEmpty then
      for run in inline (String.intercalate " " pending.toList) do
        out := out.push run
    return out.toList

/-- The bullet of a list item (`-`, `+`, an indented `*`, `1.`, `1)`) and the rest. -/
private def listBullet? (chars : List Char) (indented : Bool) : Option (String × List Char) :=
  let after (bullet : List Char) (rest : List Char) : Option (String × List Char) :=
    match rest with
    | [] => some (String.ofList bullet, [])
    | ' ' :: more => some (String.ofList bullet, more)
    | _ => none
  match chars with
  | '-' :: rest => after ['-'] rest
  | '+' :: rest => after ['+'] rest
  | '*' :: rest => if indented then after ['*'] rest else none
  | _ =>
    let digits := chars.takeWhile Char.isDigit
    match chars.drop digits.length with
    | '.' :: rest => if digits.isEmpty then none else after (digits ++ ['.']) rest
    | ')' :: rest => if digits.isEmpty then none else after (digits ++ [')']) rest
    | _ => none

private def listItem (bullet : String) (rest : List Char) : List Inline :=
  let lead : List Inline := [{ text := bullet, tone := .bullet }, { text := " " }]
  let box (text : String) (tone : Tone) (more : List Char) : List Inline :=
    lead ++ [{ text, tone }] ++ inline (String.ofList more)
  match rest with
  | '[' :: ' ' :: ']' :: more => box "[ ]" .checkOpen more
  | '[' :: '-' :: ']' :: more => box "[-]" .checkOpen more
  | '[' :: 'X' :: ']' :: more => box "[X]" .checkDone more
  | '[' :: 'x' :: ']' :: more => box "[x]" .checkDone more
  | _ => lead ++ inline (String.ofList rest)

/-- A table row: borders apart from cells. -/
private def tableRow (text : String) : List Inline :=
  if text.startsWith "|-" then [{ text, tone := .rule }]
  else
    let cells := text.splitOn "|"
    let bar : Inline := { text := "|", tone := .rule }
    Id.run do
      let mut out : Array Inline := #[]
      for cell in cells do
        for run in inline cell do
          out := out.push run
        out := out.push bar
      if out.isEmpty then
        return []
      else
        return (out.pop).toList

private def keywordLine (text : String) : List Inline :=
  match Text.findSubByte text ":" with
  | some idx =>
    let key := String.Pos.Raw.extract text ⟨0⟩ ⟨idx + 1⟩
    let value := String.Pos.Raw.extract text ⟨idx + 1⟩ ⟨text.utf8ByteSize⟩
    { text := key, tone := .keyword } :: inline value
  | none => [{ text, tone := .aux }]

/-- Read one line outside any block. Returns the line and the region it opens. -/
private def plainLine (indent : Nat) (text : String) : BodyLine × Region :=
  let lead := spaces indent
  if lowerPrefix text "#+begin_" then
    let name := (text.toLower.drop 8).toString
    let region :=
      if name.startsWith "src" || name.startsWith "example" || name.startsWith "export" then
        Region.code
      else Region.quote
    ({ role := .aux, spans := lead ++ [{ text, tone := .aux }] }, region)
  else
    if text.startsWith "#+" then ({ role := .aux, spans := lead ++ keywordLine text }, .none)
    else
      if text == "#" || text.startsWith "# " then
        ({ role := .aux, spans := lead ++ [{ text, tone := .aux }] }, .none)
      else
        if text == ":" || text.startsWith ": " then
          ({ role := .code, spans := lead ++ [{ text, tone := .code }] }, .none)
        else
          if text.startsWith "|" then ({ role := .table, spans := lead ++ tableRow text }, .none)
          else
            if
                text.startsWith "SCHEDULED:" || text.startsWith "DEADLINE:" ||
                  text.startsWith "CLOSED:" then
              ({ role := .text, spans := lead ++ planning text }, .none)
            else
              let mayBeList :=
                if h : 0 < text.utf8ByteSize then
                  let b := Text.byteAt text 0 h
                  b == 45 || b == 43 || b == 42 || (48 ≤ b && b ≤ 57)
                else false
              if mayBeList then
                match listBullet? text.toList (indent > 0) with
                | some (bullet, rest) =>
                  ({ role := .list, spans := lead ++ listItem bullet rest }, .none)
                | none => ({ role := .text, spans := lead ++ inline text }, .none)
              else ({ role := .text, spans := lead ++ inline text }, .none)

private def dropChars (s : String) (n : Nat) : String :=
  if n == 0 then s
  else
    Id.run do
      let mut pos : String.Pos.Raw := ⟨0⟩
      let mut rem := n
      while rem > 0 && !pos.atEnd s do
        pos := pos.next s
        rem := rem - 1
      return String.Pos.Raw.extract s pos ⟨s.utf8ByteSize⟩

private def classify : List String → Nat → Region → List BodyLine
  | [], _, _ => []
  | line :: rest, base, region =>
    let lineIndent := indentOf line
    let indent := lineIndent - base
    let text := Text.trim line
    match region with
    | .none =>
      let (out, next) := plainLine indent text
      out :: classify rest base next
    | .code =>
      if lowerPrefix text "#+end_" then
        { role := .aux, spans := spaces indent ++ [{ text, tone := .aux }] } ::
          classify rest base .none
      else
        let kept := dropChars line (min base lineIndent)
        { role := .code, spans := [{ text := kept, tone := .code }] } :: classify rest base .code
    | .quote =>
      if lowerPrefix text "#+end_" then
        { role := .aux, spans := spaces indent ++ [{ text, tone := .aux }] } ::
          classify rest base .none
      else
        { role := .quote, spans := spaces indent ++ inline text { text := "", italic := true } } ::
          classify rest base .quote

/-- Read the body lines of a block. Indentation shared by every line is dropped; what
remains (nested lists, code) is kept. -/
def body (lines : List String) : List BodyLine :=
  let indents := (lines.filter fun line => !(Text.trim line).isEmpty).map indentOf
  let base := indents.foldl min (indents.headD 0)
  classify lines base .none

end Markup

end JournalDomain
