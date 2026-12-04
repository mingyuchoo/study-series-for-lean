import JournalDomain.Text
import JournalDomain.Uuid

/-! References inside Org text: pages (`[[Page]]`, `[[Page][label]]`, `#tag`) and blocks
(`((uuid))`, naming the `:id:` property of the block referred to). -/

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
  target.contains "://" || target.startsWith "file:" || target.startsWith "id:" ||
    target.startsWith "mailto:" ||
    target.startsWith "attachment:"

@[inline]
def isTagChar (c : Char) : Bool :=
  match c with
  | ',' | '.' | ';' | ':' | '!' | '?' | '(' | ')' | '[' | ']' | '"' | '\'' | '#' => false
  | _ => !c.isWhitespace

private def flush (pending : List Char) (out : Array Segment) : Array Segment :=
  if pending.isEmpty then out else out.push (.plain (String.ofList pending.reverse))

private def scan (fuel : Nat) (chars : List Char) (boundary : Bool) (hasClose : Bool)
    (pending : List Char) (out : Array Segment) : Array Segment :=
  match fuel, chars with
  | 0, _ | _, [] => flush pending out
  | fuel + 1, '[' :: '[' :: rest =>
    if !hasClose then scan fuel rest false false ('[' :: '[' :: pending) out
    else
      match splitLink rest [] with
      | some (content, after) =>
        let target := (targetOf content).trimAscii.toString
        if target.isEmpty || isExternal target then
          scan fuel rest false true ('[' :: '[' :: pending) out
        else
          scan fuel after false true []
            ((flush pending out).push
              (.ref (String.ofList ('[' :: '[' :: content ++ [']', ']'])) target))
      | none => scan fuel rest false false ('[' :: '[' :: pending) out
  | fuel + 1, '#' :: rest =>
    let tag := rest.takeWhile isTagChar
    if boundary && !tag.isEmpty && tag.head? != some '+' then
      scan fuel (rest.drop tag.length) false hasClose []
        ((flush pending out).push (.ref (String.ofList ('#' :: tag)) (String.ofList tag)))
    else scan fuel rest false hasClose ('#' :: pending) out
  | fuel + 1, c :: rest => scan fuel rest (c.isWhitespace || c == '(') hasClose (c :: pending) out

/-- Break inline text into plain runs and page references. -/
def segments (text : String) : List Segment :=
  if text.isEmpty then []
  else
    if !Text.containsByte2 text 91 35 then [.plain text]
    else (scan (text.length + 1) text.toList true true [] #[]).toList

/-- Names of the pages `text` refers to, without duplicates (ignoring case). -/
def refs (text : String) : List String :=
  if !Text.containsByte2 text 91 35 then []
  else
    Id.run do
      let mut out : Array String := #[]
      for segment in segments text do
        if let .ref _ target := segment then
          let targetSlice := target.toSlice
          if !out.any fun existing => existing.toSlice.eqIgnoreAsciiCase targetSlice then
            out := out.push target
      return out.toList

/-- Whether any page reference in `text` satisfies `pred`, without allocating segments
or deduplicating when the text contains no link delimiters. -/
def anyRef (text : String) (pred : String → Bool) : Bool :=
  if !Text.containsByte2 text 91 35 then false
  else
    Id.run do
      let len := text.utf8ByteSize
      let mut i := 0
      let mut boundary := true
      let mut hasClose := true
      while i < len do
        if h : i < len then
          let b := Text.byteAt text i h
          if b == 91 then -- '['
            if hasClose then
              if hNext : i + 1 < len then
                if Text.byteAt text (i + 1) hNext == 91 then
                  match Text.findSubByte text "]]" (i + 2) with
                  | some closeIdx =>
                    let targetEnd :=
                      match Text.findSubByte text "][" (i + 2) with
                      | some sep => if sep < closeIdx then sep else closeIdx
                      | none => closeIdx
                    let target :=
                      (String.Pos.Raw.extract text ⟨i + 2⟩ ⟨targetEnd⟩).trimAscii.toString
                    if !target.isEmpty && !isExternal target then
                      if pred target then
                        return true
                      i := closeIdx + 2
                      boundary := false
                      continue
                  | none =>
                    hasClose := false
            boundary := false
            i := i + 1
          else if b == 35 && boundary then -- '#'
            let start := i + 1
            if hFirst : start < len then
              if Text.byteAt text start hFirst != 43 then -- not '+'
                let mut pos : String.Pos.Raw := ⟨start⟩
                while !pos.atEnd text do
                  let c := pos.get text
                  if isTagChar c then
                    pos := pos.next text
                  else
                    break
                if pos.byteIdx > start then
                  let tag := String.Pos.Raw.extract text ⟨start⟩ pos
                  if pred tag then
                    return true
                  i := pos.byteIdx
                  boundary := false
                  continue
            boundary := false
            i := i + 1
          else
            if b < 128 then
              boundary := b == 32 || b == 9 || b == 10 || b == 13 || b == 40
              i := i + 1
            else
              let pos : String.Pos.Raw := ⟨i⟩
              let c := pos.get text
              boundary := c.isWhitespace
              i := (pos.next text).byteIdx
        else
          break
      return false

/-- Read `uuid))`, the rest of a block reference after its opening `((`: the id and what
follows the closing parentheses. -/
def blockRef? (rest : List Char) : Option (String × List Char) :=
  let id := rest.take 36
  if Uuid.isUuid id && (rest.drop 36).take 2 == [')', ')'] then
    some (String.ofList id, rest.drop 38)
  else none

/-- Ids of the blocks `text` refers to with `((uuid))`, without duplicates (ignoring case). -/
def blockRefs (text : String) : List String :=
  let len := text.utf8ByteSize
  if len < 40 then []
  else
    Id.run do
      let mut out : Array String := #[]
      let mut i := 0
      let limit := len - 39
      while i < limit do
        if h0 : i < len then
          if Text.byteAt text i h0 == 40 then
            if h1 : i + 1 < len then
              if Text.byteAt text (i + 1) h1 == 40 then
                if h38 : i + 38 < len then
                  if h39 : i + 39 < len then
                    if
                        Text.byteAt text (i + 38) h38 == 41 &&
                          Text.byteAt text (i + 39) h39 == 41 &&
                          Uuid.isUuidAt text (i + 2) then
                      let id := String.Pos.Raw.extract text ⟨i + 2⟩ ⟨i + 38⟩
                      let idSlice := id.toSlice
                      if !out.any fun existing => existing.toSlice.eqIgnoreAsciiCase idSlice then
                        out := out.push id
        i := i + 1
      return out.toList

/-- Whether `text` contains a `((uuid))` reference matching `lowerId` (already lowercased),
with zero heap allocation. -/
def hasBlockRefLower (text lowerId : String) : Bool :=
  let len := text.utf8ByteSize
  if hl : lowerId.utf8ByteSize = 36 then
    if len < 40 then false
    else
      Id.run do
        let limit := len - 39
        let first := Text.byteAt lowerId 0 (by omega)
        for i in [0:limit] do
          if h0 : i < len then
            if Text.byteAt text i h0 == 40 then
              if h1 : i + 1 < len then
                if Text.byteAt text (i + 1) h1 == 40 then
                  if h2 : i + 2 < len then
                    if Text.asciiLowerByte (Text.byteAt text (i + 2) h2) == first then
                      if h38 : i + 38 < len then
                        if h39 : i + 39 < len then
                          if
                              Text.byteAt text (i + 38) h38 == 41 &&
                                Text.byteAt text (i + 39) h39 == 41 then
                            let mut ok := true
                            for j in [1:36] do
                              if hj : i + 2 + j < len then
                                if hlj : j < 36 then
                                  if
                                      Text.asciiLowerByte (Text.byteAt text (i + 2 + j) hj) !=
                                        Text.byteAt lowerId j (by omega) then
                                    ok := false
                                    break
                            if ok then
                              return true
        return false
  else false

end Link

end JournalDomain
