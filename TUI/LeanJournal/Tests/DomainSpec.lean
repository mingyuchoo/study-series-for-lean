import Tests.Harness

/-! Domain layer: dates, blocks, the page outline, Org text and page identities. -/

namespace Tests.DomainSpec

open JournalDomain

/-- Compile-time proof: a plain block returns to plain after four presses of the cycle key. -/
example : Marker.cycle (Marker.cycle (Marker.cycle (Marker.cycle none))) = none :=
  Marker.cycle_returns

private def page : Page :=
  Org.parse journalText

private def heads (p : Page) : List String :=
  p.blocks.toList.map Block.headText

private def levelsOf (p : Page) : List Nat :=
  p.blocks.toList.map (·.level)

private def logseqText : String :=
  "#+TITLE: Sample\n\n* TODO task :tag:\nSCHEDULED: <2026-12-05 Sat>\n:PROPERTIES:\n:id: 6571-ab\n:END:\n** child with *bold* text\n#+BEGIN_SRC lean\n* not a heading? yes it is\n#+END_SRC\n*** deep\n\n* \n*\n"

private def dateSuite : List (IO Bool) :=
  [assertEq "Date.make? rejects Feb 30" (Date.make? 2026 2 30) none,
    assertEq "Date.next crosses a month" (Date.next ⟨2026, 11, 30⟩) ⟨2026, 12, 1⟩,
    assertEq "Date.next crosses a year" (Date.next ⟨2026, 12, 31⟩) ⟨2027, 1, 1⟩,
    assertEq "Date.prev crosses into a leap February" (Date.prev ⟨2028, 3, 1⟩) ⟨2028, 2, 29⟩,
    assertEq "Date.prev crosses a year" (Date.prev ⟨2026, 1, 1⟩) ⟨2025, 12, 31⟩,
    assertEq "Date.weekdayName" today.weekdayName "Thu",
    assertEq "Date.monthWeeks pads the first and last week"
      ((Date.monthWeeks 2026 12).map fun week => week.map fun day => (day.map (·.day)).getD 0)
      [[0, 0, 1, 2, 3, 4, 5], [6, 7, 8, 9, 10, 11, 12], [13, 14, 15, 16, 17, 18, 19],
        [20, 21, 22, 23, 24, 25, 26], [27, 28, 29, 30, 31, 0, 0]],
    assertEq "Date.monthWeeks spans four to six weeks"
      ((Date.monthWeeks 2026 2).length, (Date.monthWeeks 2026 8).length) (4, 6),
    assertEq "Date.monthName" today.monthName "Dec",
    assertEq "Date.fileStem follows Logseq" today.fileStem "2026_12_03",
    assertEq "Date.title follows Logseq" today.title "Dec 3rd, 2026",
    assertEq "Date.title ordinal 11th" (Date.title ⟨2026, 1, 11⟩) "Jan 11th, 2026",
    assertEq "Date.ofTitle? reads a title back" (Date.ofTitle? "Dec 3rd, 2026") (some today),
    assertEq "Date.ofFileStem? reads a file stem" (Date.ofFileStem? "2026_12_03") (some today),
    assertEq "Date.stamp is an Org timestamp" today.stamp "<2026-12-03 Thu>",
    assertEq "Date.resolve? +N days" (Date.resolve? today "+29") (some ⟨2027, 1, 1⟩),
    assertEq "Date.resolve? tomorrow" (Date.resolve? today "Tomorrow") (some ⟨2026, 12, 4⟩),
    assertEq "Date.resolve? rejects nonsense" (Date.resolve? today "someday") none]

private def orgSuite : List (IO Bool) :=
  let folded := page.modify 1 (·.setCollapsed true)
  let scheduled := ({ title := "x" } : Block).plan .scheduled (some today)
  let both := scheduled.plan .deadline (some today.next)
  [assertEq "Org.parse reads headings" (heads page)
      ["TODO buy milk [[Groceries]]", "Study Lean #lean", "DONE first proof", "notes", "last"],
    assertEq "Org.parse reads levels" (levelsOf page) [1, 1, 2, 2, 1],
    assertEq "Org.parse splits the workflow keyword" ((page.get? 0).bind (·.marker)) (some .todo),
    assertEq "Org.parse keeps body lines" ((page.get? 3).map (·.body)) (some ["body line"]),
    assertEq "Org round trip is byte-identical" (Org.render page) journalText,
    assertEq "Org round trip keeps drawers, source blocks and blank lines"
      (Org.render (Org.parse logseqText)) (logseqText.replace "* \n" "*\n"),
    assertEq "Org.parse keeps the preamble" (Org.parse logseqText).preamble ["#+TITLE: Sample", ""],
    assertEq "Org.parse of an empty file" (Org.parse "") {},
    assertEq "Org.render of an empty page" (Org.render {}) "",
    assertEq "Org.parse normalises CRLF" (heads (Org.parse "* a\r\n* b\r\n")) ["a", "b"],
    assertTrue "bold text at line start is not a heading" (Org.parseHeading? "*bold* text").isNone,
    assertEq "keyword needs a following space" ((Org.parseHeading? "* TODOLIST").bind (·.marker))
      none,
    assertEq "Block.withHead reads a typed keyword"
      ((({} : Block).withHead "DOING write tests").marker) (some .doing),
    assertEq "Link.refs finds links and tags"
      (Link.refs "see [[Page One]] and [[Other][label]] #tag, not [#A] or [[https://x.y]]")
      ["Page One", "Other", "tag"],
    assertEq "Link.refs ignores duplicates by case" (Link.refs "[[Lean]] #lean") ["Lean"],
    assertEq "Block.plan adds a planning line" scheduled.body ["SCHEDULED: <2026-12-03 Thu>"],
    assertEq "Block.planned? reads it back" (scheduled.planned? .scheduled) (some today),
    assertEq "Block.plan replaces an existing stamp"
      ((scheduled.plan .scheduled (some today.next)).body) ["SCHEDULED: <2026-12-04 Fri>"],
    assertEq "Block.plan keeps the other kind" ((both.plan .scheduled none).planned? .deadline)
      (some today.next),
    assertEq "Block.plan removes the line" ((scheduled.plan .scheduled none).body) [],
    assertEq "setCollapsed writes a Logseq property" ((folded.get? 1).map (·.body))
      (some [":PROPERTIES:", ":collapsed: true", ":END:"]),
    assertEq "unfolding removes the drawer again"
      (Org.render (folded.modify 1 (·.setCollapsed false))) journalText,
    assertEq "displayBody hides drawers" (((Org.parse logseqText).get? 0).map Block.displayBody)
      (some ["SCHEDULED: <2026-12-05 Sat>"])]

/-- A deeper outline, folded at the blocks picked by the bits of `mask`. -/
private def foldedOutline (mask : Nat) : Page :=
  let levels := [1, 2, 3, 3, 2, 1, 2, 2, 3, 1, 1, 2, 3, 4, 2]
  let plain : Page := { blocks := (levels.map fun level => ({ level := level } : Block)).toArray }
  (List.range levels.length).foldl
    (fun acc idx => if (mask >>> idx) % 2 == 1 then acc.modify idx (·.setCollapsed true) else acc)
    plain

/-- Whether the questions answered from the neighbourhood of a block agree with the list
of shown blocks worked out from the top of the page, for every block of `p`. -/
private def localViewAgrees (p : Page) : Bool :=
  let shown := p.visible
  (List.range p.size).all fun idx =>
    match shown.idxOf? idx with
    | none => !p.isShown idx && (p.foldedInto? idx) == (shown.filter (· < idx)).back?
    | some pos =>
      p.isShown idx &&
        [0, 1, 2, 5, 40].all fun limit =>
          p.shownBefore idx limit == shown.extract (pos - limit) pos &&
            p.shownFrom idx limit == shown.extract pos (pos + limit + 1)

private def outlineSuite : List (IO Bool) :=
  let folded := page.modify 1 (·.setCollapsed true)
  [assertTrue "visibility around a block agrees with the whole-page walk, however it is folded"
      ((List.range 2048).all fun mask => localViewAgrees (foldedOutline (mask * 13))),
    assertEq "foldedInto? names the outermost folded ancestor"
      ((foldedOutline 0b11).foldedInto? 3, (foldedOutline 0b10).foldedInto? 3,
        (foldedOutline 0).foldedInto? 3)
      (some 0, some 1, none),
    assertEq "subtreeEnd spans the children" (page.subtreeEnd 1) 4,
    assertEq "subtreeEnd of a leaf" (page.subtreeEnd 4) 5,
    assertTrue "hasChildren" (page.hasChildren 1 && !page.hasChildren 0),
    assertEq "visible shows everything when unfolded" page.visible #[0, 1, 2, 3, 4],
    assertEq "visible hides folded children" folded.visible #[0, 1, 4],
    assertEq "indent shifts the whole subtree" ((page.indent 1).map levelsOf)
      (some [1, 2, 3, 3, 1]),
    assertTrue "indent needs a previous sibling" (page.indent 0).isNone,
    assertTrue "indent refuses a first child" (page.indent 2).isNone,
    assertEq "indent unfolds the new parent"
      (((folded.indent 4).bind (·.get? 1)).map Block.collapsed) (some false),
    assertEq "outdent" ((page.outdent 3).map levelsOf) (some [1, 1, 2, 1, 1]),
    assertTrue "outdent refuses the top level" (page.outdent 0).isNone,
    assertEq "moveDown swaps subtrees" ((page.moveDown 0).map fun (p, idx) => (heads p, idx))
      (some
        (["Study Lean #lean", "DONE first proof", "notes", "TODO buy milk [[Groceries]]", "last"],
          3)),
    assertEq "moveUp swaps subtrees" ((page.moveUp 4).map fun (p, idx) => (levelsOf p, idx))
      (some ([1, 1, 1, 2, 2], 1)),
    assertTrue "moveUp stays inside the parent" (page.moveUp 2).isNone,
    assertTrue "moveDown refuses the last sibling" (page.moveDown 3).isNone,
    assertEq "remove takes the subtree"
      ((page.remove 1).map fun (cut, rest) => (cut.size, heads rest))
      (some (3, ["TODO buy milk [[Groceries]]", "last"])),
    assertEq "insertNear re-levels pasted blocks"
      (levelsOf (page.insertNear .after 2 (page.subtree 1)).1) [1, 1, 2, 2, 3, 3, 2, 1],
    assertEq "insertNear on an empty page"
      (levelsOf (({} : Page).insertNear .after 0 #[{ level := 3 }]).1) [1],
    assertEq "openCount" page.openCount 1]

/-- Ids of every kind, valid or not, to compare pairwise. -/
private def sameSamples : List PageId :=
  [.journal today, .journal today.next, .journal ⟨2026, 1, 3⟩, .journal ⟨2026, 13, 3⟩,
    .journal ⟨2026, 0, 3⟩, .journal ⟨2025, 12, 3⟩, .named "Dec 3rd, 2026", .named "jan 3rd, 2026",
    .named "Lean", .named "LEAN", .named "Leam", .named "Le n is", .named "한글 페이지 이름", .named ""]

private def pageIdSuite : List (IO Bool) :=
  [assertEq "journal path" (PageId.journal today).path "journals/2026_12_03.org",
    assertEq "page path encodes namespaces" (PageId.named "Lean/Tactics").path
      "pages/Lean___Tactics.org",
    assertEq "ofPath? journal" (PageId.ofPath? "journals/2026_12_03.org") (some (.journal today)),
    assertEq "ofPath? page" (PageId.ofPath? "pages/Lean___Tactics.org")
      (some (.named "Lean/Tactics")),
    assertEq "ofPath? ignores other files" (PageId.ofPath? "pages/notes.md") none,
    assertEq "ofTitle recognises journal titles" (PageId.ofTitle "Dec 3rd, 2026") (.journal today),
    assertEq "ofTitle recognises ISO dates" (PageId.ofTitle "2026-12-03") (.journal today),
    assertTrue "page names compare case-insensitively" ((PageId.named "lean").same (.named "Lean")),
    assertTrue "a page named like a journal title is that journal"
      ((PageId.named "dec 3rd, 2026").same (.journal today) &&
        (PageId.journal today).same (.named "DEC 3RD, 2026")),
    assertTrue "same agrees with comparing keys"
      (sameSamples.all fun a => sameSamples.all fun b => a.same b == (a.key == b.key))]

/-- Inline runs as `(text, tone)` pairs. -/
private def tones (runs : List Inline) : List (String × Tone) :=
  runs.map fun run => (run.text, run.tone)

private def roles (lines : List String) : List LineRole :=
  (Markup.body lines).map (·.role)

private def bodyText (lines : List String) : List String :=
  (Markup.body lines).map fun line => String.join (line.spans.map (·.text))

private def markupSuite : List (IO Bool) :=
  [assertEq "Markup hides emphasis markers" (Markup.inline "a *b* /c/ _d_ +e+ f")
      [{ text := "a " }, { text := "b", bold := true }, { text := " " },
        { text := "c", italic := true }, { text := " " }, { text := "d", underline := true },
        { text := " " }, { text := "e", strike := true }, { text := " f" }],
    assertEq "Markup reads code and verbatim" (tones (Markup.inline "=v= and ~c~"))
      [("v", .verbatim), (" and ", .plain), ("c", .code)],
    assertEq "Markup nests emphasis" (Markup.inline "*a /b/*")
      [{ text := "a ", bold := true }, { text := "b", bold := true, italic := true }],
    assertEq "Markup leaves arithmetic, paths and identifiers alone"
      (Markup.inline "2 * 3 * 4, a/b/c, snake_case_name, 1 +2 and +3")
      [{ text := "2 * 3 * 4, a/b/c, snake_case_name, 1 +2 and +3" }],
    assertEq "Markup lets a Korean particle follow the marker" (Markup.inline "*굵게*는")
      [{ text := "굵게", bold := true }, { text := "는" }],
    assertEq "Markup shows links by their label"
      (tones (Markup.inline "[[Page]] [[Other][label]] [[https://x.y][site]] #tag"))
      [("Page", .pageRef), (" ", .plain), ("label", .pageRef), (" ", .plain), ("site", .link),
        (" ", .plain), ("#tag", .pageRef)],
    assertEq "Markup reads timestamps and priorities"
      (tones (Markup.inline "[#A] due <2026-12-05 Sat> [2026-12-01 Tue] [x]"))
      [("[#A]", .priority), (" due ", .plain), ("<2026-12-05 Sat>", .timestamp), (" ", .plain),
        ("[2026-12-01 Tue]", .timestamp), (" [x]", .plain)],
    assertEq "Markup.title splits heading tags" (tones (Markup.title "task :home:work:"))
      [("task ", .plain), (":home:work:", .tag)],
    assertEq "Markup.title keeps a lone colon word" (tones (Markup.title ":tag:"))
      [(":tag:", .plain)],
    assertEq "Markup.body classifies lines"
      (roles
        ["text", "- [ ] item", "1. one", "| a | b |", "|---+---|", "#+BEGIN_SRC lean", "- x",
          "#+END_SRC", "#+BEGIN_QUOTE", "- x", "#+END_QUOTE", "# note", "#+KEY: v", ": fixed"])
      [.text, .list, .list, .table, .table, .aux, .code, .aux, .aux, .quote, .aux, .aux, .aux,
        .code],
    assertEq "Markup.body reads checkboxes" (tones (((Markup.body ["- [X] done"]).headD {}).spans))
      [("-", .bullet), (" ", .plain), ("[X]", .checkDone), (" done", .plain)],
    assertEq "Markup.body picks out planning keywords"
      (tones
        (((Markup.body ["SCHEDULED: <2026-12-05 Sat> DEADLINE: <2026-12-06 Sun>"]).headD {}).spans))
      [("SCHEDULED:", .keyword), (" ", .plain), ("<2026-12-05 Sat>", .timestamp), (" ", .plain),
        ("DEADLINE:", .keyword), (" ", .plain), ("<2026-12-06 Sun>", .timestamp)],
    assertEq "Markup.body drops shared indentation but keeps nesting and code"
      (bodyText ["  - a", "    - b", "  #+begin_src", "    x := 1", "", "  #+end_src"])
      ["- a", "  - b", "#+begin_src", "  x := 1", "", "#+end_src"],
    assertEq "displayBody keeps blank lines inside blocks"
      (({ body := ["", "#+BEGIN_SRC", "a", "", ":b:", "#+END_SRC", ""] } : Block).displayBody)
      ["#+BEGIN_SRC", "a", "", ":b:", "#+END_SRC"],
    assertEq "Markup handles repeated unmatched delimiters in linear time"
      (let repeated := String.join (List.replicate 2000 " *a [[b")
       Markup.inline repeated)
      [{ text := String.join (List.replicate 2000 " *a [[b") }],
    assertEq "Link.refs handles repeated unclosed brackets in linear time"
      (Link.refs (String.join (List.replicate 2000 "[[unclosed "))) []]

private def blockRefSuite : List (IO Bool) :=
  let (first, seed) := Uuid.generate 0
  let (second, _) := Uuid.generate seed
  let planned := ({ title := "x" } : Block).plan .scheduled (some today)
  let tagged := planned.withId targetId
  let ideas := Org.parse ((refFiles.getD 1 ("", "")).2)
  [assertTrue "Uuid.isUuid accepts a UUID" (Uuid.isUuid targetId.toList),
    assertTrue "Uuid.isUuid rejects other text" !(Uuid.isUuid "not-a-uuid".toList),
    assertTrue "Uuid.generate makes a UUID" (Uuid.isUuid first.toList),
    assertEq "Uuid.generate marks version 4" (first.toList.getD 14 ' ') '4',
    assertTrue "Uuid.generate marks the variant"
      ("89ab".toList.contains (first.toList.getD 19 ' ')),
    assertTrue "Uuid.generate moves on with the next seed" (first != second),
    assertEq "Link.blockRefs finds ((uuid)) once, ignoring case"
      (Link.blockRefs s!"a (({targetId})) b ((({targetId.toUpper}))) ((word)) (( ))") [targetId],
    assertEq "Link.refs leaves block references alone" (Link.refs s!"(({targetId}))") [],
    assertEq "Block.id? reads the drawer" ((ideas.get? 1).bind Block.id?) (some targetId),
    assertEq "Block.id? reads an upper-case key"
      (({ body := [":PROPERTIES:", ":ID:  abc", ":END:"] } : Block).id?) (some "abc"),
    assertEq "Block.id? ignores text outside the drawer" (({ body := [":id: abc"] } : Block).id?)
      none,
    assertEq "Block.withId writes the drawer below planning lines" tagged.body
      ["SCHEDULED: <2026-12-03 Thu>", ":PROPERTIES:", s!":id: {targetId}", ":END:"],
    assertEq "Block.withId keeps an existing id" (tagged.withId "other") tagged,
    assertEq "folding keeps the id" ((tagged.setCollapsed true).setCollapsed false) tagged,
    assertEq "Page.findId? ignores case" (ideas.findId? targetId.toUpper) (some 1),
    assertEq "Markup reads a block reference"
      (tones (Markup.inline s!"see (({targetId})) and ((prose))"))
      [("see ", .plain), (targetId, .blockRef), (" and ((prose))", .plain)],
    assertEq "Markup.plain resolves block references"
      (Markup.plain s!"*see* (({targetId}))" fun _ => some "there") "see there",
    assertEq "Markup.plain keeps an unresolved reference" (Markup.plain s!"(({targetId}))")
      s!"(({targetId}))"]

private def textSuite : List (IO Bool) :=
  [assertEq "Text.asciiLowerByte folds A-Z only" ([64, 65, 90, 91, 97, 200].map Text.asciiLowerByte)
      [64, 97, 122, 91, 97, 200],
    assertEq "Text.findSubByte finds the first occurrence" (Text.findSubByte "abcabc" "bc")
      (some 1),
    assertEq "Text.findSubByte starts where it is told" (Text.findSubByte "abcabc" "bc" 2) (some 4),
    assertEq "Text.findSubByte recovers from a partial match" (Text.findSubByte "aab" "ab")
      (some 1),
    assertEq "Text.findSubByte counts bytes, not characters" (Text.findSubByte "한글 a" "a") (some 7),
    assertEq "Text.findSubByte misses" (Text.findSubByte "abc" "x") none,
    assertEq "Text.findSubByte: a needle longer than the text" (Text.findSubByte "ab" "abc") none,
    assertEq "Text.findSubByte: no room left after the start" (Text.findSubByte "abc" "bc" 2) none,
    assertEq "Text.findSubByte: the empty needle is found at the start"
      (Text.findSubByte "abc" "" 3, Text.findSubByte "abc" "" 4) (some 3, none),
    assertEq "Text.findSubWith folds both sides"
      (Text.findSubWith Text.asciiLowerByte Text.asciiLowerByte "Hello" "LL") (some 2),
    assertEq "Text.findSubWith is exact with the identity" (Text.findSubWith id id "Hello" "LL")
      none,
    assertTrue "Text.containsFoldLower ignores the case of the text"
      (Text.containsFoldLower "Hello World" "world"),
    assertTrue "Text.containsFoldLower expects a lowercased needle"
      !(Text.containsFoldLower "Hello World" "World"),
    assertTrue "Text.containsFoldLower: the empty needle" (Text.containsFoldLower "" ""),
    assertTrue "Text.hasPrefixFoldLower ignores the case of the text"
      (Text.hasPrefixFoldLower "SCHEDULED: x" "scheduled:"),
    assertTrue "Text.hasPrefixFoldLower: a different first byte"
      !(Text.hasPrefixFoldLower "xbc" "abc"),
    assertTrue "Text.hasPrefixFoldLower: text shorter than the prefix"
      !(Text.hasPrefixFoldLower "ab" "abc"),
    assertTrue "Text.hasPrefixFoldLower: the empty prefix" (Text.hasPrefixFoldLower "abc" ""),
    assertEq "Text.containsByte2 finds either byte"
      (["a[b", "a#b", "ab", ""].map (Text.containsByte2 · 91 35)) [true, true, false, false],
    assertEq "Text.findSub finds the first occurrence" (Text.findSub "hello".toList "l".toList)
      (some 2),
    assertEq "Text.findSub misses" (Text.findSub "ab".toList "x".toList) none,
    assertEq "Text.findSub: the empty needle"
      (Text.findSub "ab".toList [], Text.findSub [] [], Text.findSub [] "x".toList)
      (some 0, some 0, none),
    assertEq "Text.zeroPad pads on the left" (Text.zeroPad 4 "12") "0012",
    assertEq "Text.zeroPad never cuts" (Text.zeroPad 1 "123") "123",
    assertEq "Text.padNat" (Text.padNat 2 3, Text.padNat 4 2026, Text.padNat 2 123)
      ("03", "2026", "123"),
    assertEq "Text.hex is lowercase and padded" (Text.hex 2 255, Text.hex 4 10, Text.hex 2 0)
      ("ff", "000a", "00")]

private def markers : List Marker :=
  [.todo, .doing, .now, .later, .waiting, .done, .canceled]

private def blockSuite : List (IO Bool) :=
  let task : Block := { marker := some .todo, title := "a", body := ["b", "c"] }
  [assertEq "Marker.label" (markers.map Marker.label)
      ["TODO", "DOING", "NOW", "LATER", "WAITING", "DONE", "CANCELED"],
    assertEq "Marker.parse? reads every label back" (markers.map fun m => Marker.parse? m.label)
      (markers.map some),
    assertEq "Marker.parse? accepts the British spelling" (Marker.parse? "CANCELLED")
      (some .canceled),
    assertEq "Marker.parse? is case-sensitive" (Marker.parse? "todo") none,
    assertEq "Marker.isOpen: only finished work is closed" (markers.map Marker.isOpen)
      [true, true, true, true, true, false, false],
    assertEq "Planning.keyword" ([Planning.scheduled, .deadline].map Planning.keyword)
      ["SCHEDULED", "DEADLINE"],
    assertEq "Block.parseHead splits keyword and title" (Block.parseHead "TODO buy milk")
      (some .todo, "buy milk"),
    assertEq "Block.parseHead: a keyword alone" (Block.parseHead "DONE") (some .done, ""),
    assertEq "Block.parseHead: the longest keyword" (Block.parseHead "CANCELLED x")
      (some .canceled, "x"),
    assertEq "Block.parseHead keeps further spaces in the title" (Block.parseHead "TODO  two")
      (some .todo, " two"),
    assertEq "Block.parseHead: an unknown capital word" (Block.parseHead "TODOLIST x")
      (none, "TODOLIST x"),
    assertEq "Block.parseHead: a lowercase keyword" (Block.parseHead "Todo x") (none, "Todo x"),
    assertEq "Block.parseHead: a capital word too long for a keyword"
      (Block.parseHead "ABCDEFGHIJK x") (none, "ABCDEFGHIJK x"),
    assertEq "Block.parseHead of nothing" (Block.parseHead "") (none, ""),
    assertEq "Block.cycleMarker steps the workflow, leaving the rest" task.cycleMarker
      { task with marker := some .doing },
    assertEq "Block.cycleMarker starts a plain block" (({} : Block).cycleMarker.marker)
      (some .todo),
    assertEq "Block.isOpen: open, finished and plain"
      ([some Marker.todo, some .done, none].map fun marker => ({ marker } : Block).isOpen)
      [true, false, false],
    assertEq "Block.fullText joins heading and body" task.fullText "TODO a\nb\nc",
    assertEq "Block.fullText of a bare heading" ({ title := "a" } : Block).fullText "a",
    assertEq "Org.renderHeading writes stars, keyword and title"
      (Org.renderHeading { level := 2, marker := some .todo, title := "x" }) "** TODO x",
    assertEq "Org.renderHeading: an empty heading is only stars" (Org.renderHeading { level := 3 })
      "***",
    assertEq "Markup.splitTags splits trailing tags" (Markup.splitTags "title :work:home:")
      ("title ", ":work:home:"),
    assertEq "Markup.splitTags: no tags" (Markup.splitTags "title") ("title", ""),
    assertEq "Markup.splitTags: tags need a title before them" (Markup.splitTags ":work:")
      (":work:", ""),
    assertEq "Markup.splitTags: a trailing colon is not a tag" (Markup.splitTags "note to self:")
      ("note to self:", ""),
    assertEq "Markup.splitTags: an empty tag word" (Markup.splitTags "a ::") ("a ::", ""),
    assertEq "Markup.splitTags of nothing" (Markup.splitTags "") ("", "")]

private def calendarSuite : List (IO Bool) :=
  let samples : List Date :=
    [today, today.next, ⟨2026, 11, 3⟩, ⟨2027, 12, 3⟩, ⟨2026, 0, 3⟩, ⟨2026, 1, 3⟩, ⟨2026, 13, 3⟩]
  [assertEq "Date.isLeapYear follows the Gregorian rule"
      ([2024, 2026, 1900, 2000].map Date.isLeapYear) [true, false, false, true],
    assertEq "Date.daysInMonth"
      ([(2026, 2), (2028, 2), (2026, 4), (2026, 11), (2026, 12)].map fun (y, m) =>
        Date.daysInMonth y m)
      [28, 29, 30, 30, 31],
    assertEq "Date.step goes either way" (today.step .earlier, today.step .later)
      (⟨2026, 12, 2⟩, ⟨2026, 12, 4⟩),
    assertEq "Date.weekday counts from Sunday"
      ([today, ⟨2000, 1, 1⟩, ⟨2024, 2, 29⟩, ⟨2026, 12, 6⟩].map Date.weekday) [4, 6, 4, 0],
    assertEq "Date.iso pads every part" (today.iso, (⟨33, 1, 2⟩ : Date).iso)
      ("2026-12-03", "0033-01-02"),
    assertTrue "Date.sameTitle agrees with comparing the titles"
      (samples.all fun a => samples.all fun b => a.sameTitle b == (a.title == b.title)),
    assertTrue "Date.sameTitle tells neighbouring days apart" !(today.sameTitle today.next),
    assertEq "Date.ofIso? reads an ISO date" (Date.ofIso? "2026-12-03") (some today),
    assertEq "Date.ofIso? trims and takes short parts" (Date.ofIso? "  2026-12-3 ") (some today),
    assertEq "Date.ofIso? rejects a day that does not exist" (Date.ofIso? "2026-02-30") none,
    assertEq "Date.ofIso? rejects other shapes"
      (["20261203", "2026-12", "a-b-c", "1-1", ""].map Date.ofIso?) [none, none, none, none, none]]

private def layoutSuite : List (IO Bool) :=
  [assertEq "Folder.parse? reads the two directory names"
      (["journals", "pages", "Journals", "notes"].map Folder.parse?)
      [some .journals, some .pages, none, none],
    assertEq "PageFile.ofStem adds the extension" (PageFile.ofStem "Lean") "Lean.org",
    assertEq "PageFile.hasExtension" (["a.org", "a.md", "org"].map PageFile.hasExtension)
      [true, false, false],
    assertEq "PageFile.stem? takes the extension off" (PageFile.stem? "2026_12_03.org")
      (some "2026_12_03"),
    assertEq "PageFile.stem? needs a name and the extension" ([".org", "a.md"].map PageFile.stem?)
      [none, none],
    assertEq "PageFile.path joins folder and file" (PageFile.path .pages "Lean.org")
      "pages/Lean.org",
    assertEq "PageFile.split? reads a path back" (PageFile.split? "journals/2026_12_03.org")
      (some (.journals, "2026_12_03.org")),
    assertEq "PageFile.split? wants one known directory level"
      (["notes/a.org", "a.org", "pages/a/b.org"].map PageFile.split?) [none, none, none],
    assertEq "PageId.isJournal" ((PageId.journal today).isJournal, (PageId.named "Lean").isJournal)
      (true, false)]

private def linkSuite : List (IO Bool) :=
  let anything : String → Bool := fun _ => true
  [assertEq "Link.isTagChar stops at punctuation and space"
      ("a한-_,.;:!?()[]\"'# ".toList.map Link.isTagChar)
      ([true, true, true, true] ++ List.replicate 14 false),
    assertEq "Link.segments of nothing" (Link.segments "") [],
    assertEq "Link.segments of plain text" (Link.segments "plain text") [.plain "plain text"],
    assertEq "Link.segments cuts out links and tags"
      (Link.segments "see [[Page One]] and [[Other][label]] #tag, not [#A] or [[https://x.y]]")
      [.plain "see ", .ref "[[Page One]]" "Page One", .plain " and ",
        .ref "[[Other][label]]" "Other", .plain " ", .ref "#tag" "tag",
        .plain ", not [#A] or [[https://x.y]]"],
    assertTrue "Link.anyRef finds a link" (Link.anyRef "a [[Lean]] b" (· == "Lean")),
    assertTrue "Link.anyRef finds the target of a labelled link"
      (Link.anyRef "[[Other][label]]" (· == "Other")),
    assertTrue "Link.anyRef finds a tag after a link" (Link.anyRef "[[Lean]] #tag." (· == "tag")),
    assertTrue "Link.anyRef finds a tag after an unclosed link" (Link.anyRef "[[abc #t" (· == "t")),
    assertTrue "Link.anyRef: no reference matches" !(Link.anyRef "[[Lean]] #tag" (· == "other")),
    assertEq "Link.anyRef sees no reference in these"
      (["plain", "", "[[https://x.y]]", "[#A]", "a#b", "#+TITLE: x", "[[ ]]", "#"].map
        (Link.anyRef · anything))
      (List.replicate 8 false),
    assertEq "Link.blockRef? reads the id and what follows"
      (Link.blockRef? s!"{targetId})) tail".toList) (some (targetId, " tail".toList)),
    assertEq "Link.blockRef? needs the closing parentheses"
      (Link.blockRef? s!"{targetId}) tail".toList) none,
    assertEq "Link.blockRef? needs a UUID" (Link.blockRef? "word))".toList) none,
    assertTrue "Link.hasBlockRefLower finds the reference, ignoring case"
      (Link.hasBlockRefLower s!"a (({targetId.toUpper})) b" targetId),
    assertTrue "Link.hasBlockRefLower: a reference at the very end"
      (Link.hasBlockRefLower s!"(({targetId}))" targetId),
    assertTrue "Link.hasBlockRefLower: another id"
      !(Link.hasBlockRefLower s!"((00000000-0000-4000-8000-000000000000))" targetId),
    assertTrue "Link.hasBlockRefLower: an id that differs in its last digit"
      !(Link.hasBlockRefLower s!"(({targetId.dropEnd 1}6))" targetId),
    assertTrue "Link.hasBlockRefLower: not closed"
      !(Link.hasBlockRefLower s!"(({targetId}) and more" targetId),
    assertTrue "Link.hasBlockRefLower: the bare id is no reference"
      !(Link.hasBlockRefLower s!"see {targetId} here" targetId),
    assertTrue "Link.hasBlockRefLower: text too short to hold one"
      !(Link.hasBlockRefLower "((abc))" targetId),
    assertTrue "Link.hasBlockRefLower: an id of the wrong length"
      !(Link.hasBlockRefLower "((abc)) and enough text to hold a whole reference" "abc"),
    assertEq "Uuid.isHexByte takes digits and a-f in either case"
      ("09afAF/:gG`@".toList.map fun c => Uuid.isHexByte c.toNat.toUInt8)
      ([true, true, true, true, true, true] ++ List.replicate 6 false),
    assertTrue "Uuid.isUuidAt reads a UUID inside a text" (Uuid.isUuidAt s!"xx{targetId}yy" 2),
    assertTrue "Uuid.isUuidAt takes upper case" (Uuid.isUuidAt targetId.toUpper 0),
    assertTrue "Uuid.isUuidAt: off by one" !(Uuid.isUuidAt s!"xx{targetId}yy" 1),
    assertTrue "Uuid.isUuidAt: too few bytes left" !(Uuid.isUuidAt targetId 1),
    assertTrue "Uuid.isUuidAt: a hyphen out of place"
      !(Uuid.isUuidAt "111111112-222-4333-8444-555555555555" 0),
    assertTrue "Uuid.isUuidAt: a letter past f"
      !(Uuid.isUuidAt "1111111g-2222-4333-8444-555555555555" 0)]

private def pageSuite : List (IO Bool) :=
  let level (n : Nat) : Block := { level := n }
  let folded := page.toggleFold 1
  [assertTrue "Page.isBlank: an empty page" ({} : Page).isBlank,
    assertTrue "Page.isBlank: a preamble is worth keeping"
      !({ preamble := ["#+TITLE: x"] } : Page).isBlank,
    assertTrue "Page.isBlank: a block is worth keeping" !page.isBlank,
    assertEq "Page.levelAt reads the level, 0 past the end" ([0, 2, 4, 5].map page.levelAt)
      [1, 2, 1, 0],
    assertEq "Page.slice takes [start, stop)" ((page.slice 1 3).toList.map Block.headText)
      ["Study Lean #lean", "DONE first proof"],
    assertEq "Page.slice past the end" (page.slice 4 9).size 1,
    assertEq "Page.splice replaces a range" (heads (page.splice 1 4 #[{ title := "x" }]))
      ["TODO buy milk [[Groceries]]", "x", "last"],
    assertEq "Page.splice inserts into an empty range"
      (heads (page.splice 5 5 #[{ title := "x" }])).getLast? (some "x"),
    assertEq "Page.splice deletes with no replacement" (page.splice 0 4 #[]).size 1,
    assertEq "Page.splice keeps the preamble"
      (({ preamble := ["p"], blocks := #[level 1] } : Page).splice 0 1 #[]) { preamble := ["p"] },
    assertEq "Page.prevSibling? finds the block above on the same level"
      ([3, 4].map page.prevSibling?) [some 2, some 1],
    assertEq "Page.prevSibling?: a first child and the first block have none"
      ([2, 0].map page.prevSibling?) [none, none],
    assertEq "Page.relevel moves a subtree up"
      ((Page.relevel #[level 2, level 3, level 4] 1).toList.map (·.level)) [1, 2, 3],
    assertEq "Page.relevel moves a subtree down"
      ((Page.relevel #[level 1, level 2] 4).toList.map (·.level)) [4, 5],
    assertEq "Page.relevel never goes above the first level"
      ((Page.relevel #[level 3, level 1] 1).toList.map (·.level)) [1, 1],
    assertEq "Page.relevel of nothing" (Page.relevel #[] 3) #[],
    assertEq "Page.toggleFold folds a block with children"
      (folded.map fun p => (p.get? 1).map (·.collapsed)) (some (some true)),
    assertEq "Page.toggleFold unfolds it again" (folded.bind (·.toggleFold 1)) (some page),
    assertEq "Page.toggleFold: a block without children" (page.toggleFold 0) none,
    assertEq "Page.toggleFold: past the end" (page.toggleFold 9) none]

private def stackStressSuite : List (IO Bool) :=
  -- 150,000-line body would overflow the default 8 MiB stack if any of these were non-tail recursive.
  let longBody : List String := List.replicate 150000 "plain line"
  let drawerAtEnd : Block :=
    { title := "deep", body := longBody ++ [":PROPERTIES:", ":collapsed: true", ":END:"] }
  let planningAtEnd : Block :=
    { title := "deep", body := longBody ++ ["SCHEDULED: <2026-12-03 Thu>"] }
  let planningPrefix : Block :=
    { title := "deep", body := List.replicate 150000 "CLOSED: [2026-12-01 Tue]" }
  [assertEq "Block.displayBody handles a 150,000-line body without stack overflow"
      drawerAtEnd.displayBody.length 150000,
    assertEq "Markup.body handles 150,000 lines without stack overflow"
      (Markup.body longBody).length 150000,
    assertEq "Block.setCollapsed unfolds a 150,000-line body without stack overflow"
      (drawerAtEnd.setCollapsed false).body.length 150000,
    assertEq "Block.setCollapsed folds after 150,000 planning lines without stack overflow"
      (planningPrefix.setCollapsed true).body.length 150003,
    assertEq "Block.plan updates a timestamp after 150,000 lines without stack overflow"
      (planningAtEnd.plan .scheduled (some today.next)).body.length 150001]

def suite : List (IO Bool) :=
  dateSuite ++ orgSuite ++ outlineSuite ++ pageIdSuite ++ markupSuite ++ blockRefSuite ++
    textSuite ++
    blockSuite ++
    calendarSuite ++
    layoutSuite ++
    linkSuite ++
    pageSuite ++
    stackStressSuite

end Tests.DomainSpec
