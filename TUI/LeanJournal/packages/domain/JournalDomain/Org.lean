import JournalDomain.Page

/-! Reading and writing the subset of Org syntax the outline needs. Headings become
blocks; every other line is kept verbatim, so unknown syntax survives a round trip. -/

namespace JournalDomain.Org

/-- A heading line is one or more stars followed by a space (or nothing at all). -/
def parseHeading? (line : String) : Option Block :=
  let chars := line.toList
  let stars := chars.takeWhile (· == '*')
  if stars.isEmpty then none
  else
    match chars.drop stars.length with
    | [] => some { level := stars.length }
    | ' ' :: text => some (({ level := stars.length } : Block).withHead (String.ofList text))
    | _ => none

private def stripCr (line : String) : String :=
  let chars := line.toList
  if chars.getLast? == some '\r' then String.ofList chars.dropLast else line

/-- Parse the text of an `.org` file. Total: any text is some page. -/
def parse (text : String) : Page :=
  let raw := (text.splitOn "\n").map stripCr
  let lines := if raw.getLast? == some "" then raw.dropLast else raw
  let (preamble, blocks) :=
    lines.foldl
      (fun (acc : Array String × Array Block) line =>
        match parseHeading? line with
        | some block => (acc.1, acc.2.push block)
        | none =>
          if acc.2.isEmpty then (acc.1.push line, acc.2)
          else
            (acc.1,
              acc.2.modify (acc.2.size - 1) fun block => { block with body := line :: block.body }))
      (#[], #[])
  { preamble := preamble.toList
    blocks := blocks.map fun block => { block with body := block.body.reverse } }

def renderHeading (block : Block) : String :=
  let stars := String.ofList (List.replicate block.level '*')
  if block.headText.isEmpty then stars else stars ++ " " ++ block.headText

/-- Write a page back as `.org` text. -/
def render (page : Page) : String :=
  let lines :=
    page.preamble ++ page.blocks.toList.flatMap fun block => renderHeading block :: block.body
  if lines.isEmpty then "" else String.intercalate "\n" lines ++ "\n"

end JournalDomain.Org
