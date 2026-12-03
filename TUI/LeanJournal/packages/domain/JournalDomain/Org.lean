import JournalDomain.Page

/-! Reading and writing the subset of Org syntax the outline needs. Headings become
blocks; every other line is kept verbatim, so unknown syntax survives a round trip. -/

namespace JournalDomain.Org

/-- A heading line is one or more stars followed by a space (or nothing at all). -/
def parseHeading? (line : String) : Option Block :=
  let len := line.utf8ByteSize
  if h0 : 0 < len then
    if Text.byteAt line 0 h0 != 42 then none
    else
      Id.run do
        let mut stars := 1
        while stars < len do
          if h : stars < len then
            if Text.byteAt line stars h == 42 then
              stars := stars + 1
            else
              break
          else
            break
        if stars == len then
          return some { level := stars }
        else if h : stars < len then
          if Text.byteAt line stars h == 32 then
            let head := String.Pos.Raw.extract line ⟨stars + 1⟩ ⟨len⟩
            return some (({ level := stars } : Block).withHead head)
          else
            return none
        else
          return none
  else none

/-- Tail-recursive line scanner for `Org.parse` (compiles to a zero-allocation C loop). -/
private def parseLine (line : String) (preamble : Array String) (blocks : Array Block) :
    Array String × Array Block :=
  match parseHeading? line with
  | some block => (preamble, blocks.push block)
  | none =>
    if blocks.isEmpty then (preamble.push line, blocks)
    else
      (preamble,
        blocks.modify (blocks.size - 1) fun block => { block with body := line :: block.body })

private def parseLoop (text : String) (i lineStart : Nat) (preamble : Array String)
    (blocks : Array Block) : Array String × Array Block :=
  if h : i < text.utf8ByteSize then
    if Text.byteAt text i h == 10 then
      let lineEnd :=
        if hgt : i > lineStart then
          if Text.byteAt text (i - 1) (by omega) == 13 then i - 1 else i
        else i
      let line := String.Pos.Raw.extract text ⟨lineStart⟩ ⟨lineEnd⟩
      let (preamble, blocks) := parseLine line preamble blocks
      parseLoop text (i + 1) (i + 1) preamble blocks
    else
      parseLoop text (i + 1) lineStart preamble blocks
  else if hlt : lineStart < text.utf8ByteSize then
    let lineEnd :=
      if Text.byteAt text (text.utf8ByteSize - 1) (by omega) == 13 then
        text.utf8ByteSize - 1
      else text.utf8ByteSize
    let line := String.Pos.Raw.extract text ⟨lineStart⟩ ⟨lineEnd⟩
    parseLine line preamble blocks
  else (preamble, blocks)
termination_by text.utf8ByteSize - i

/-- Parse the text of an `.org` file. Total: any text is some page. -/
def parse (text : String) : Page :=
  if text.isEmpty then {}
  else
    let (preamble, blocks) := parseLoop text 0 0 #[] #[]
    { preamble := preamble.toList
      blocks := blocks.map fun block => { block with body := block.body.reverse } }

def renderHeading (block : Block) : String :=
  let stars := "".pushn '*' block.level
  if block.headText.isEmpty then stars else stars ++ " " ++ block.headText

/-- Write a page back as `.org` text. -/
def render (page : Page) : String :=
  if page.preamble.isEmpty && page.blocks.isEmpty then ""
  else
    Id.run do
      let mut out := ""
      for line in page.preamble do
        out := out ++ line
        out := out.push '\n'
      for block in page.blocks do
        out := out.pushn '*' block.level
        match block.marker with
        | none =>
          if !block.title.isEmpty then
            out := out.push ' '
            out := out ++ block.title
        | some marker =>
          out := out.push ' '
          out := out ++ marker.label
          if !block.title.isEmpty then
            out := out.push ' '
            out := out ++ block.title
        out := out.push '\n'
        for line in block.body do
          out := out ++ line
          out := out.push '\n'
      return out

end JournalDomain.Org
