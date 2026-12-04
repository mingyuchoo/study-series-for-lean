import JournalTerminal
import Tests.Harness

/-! Terminal codec (pure): the key decoder state machine and the ANSI encoder. -/

namespace Tests.TerminalSpec

open JournalApplication JournalPresentation JournalTerminal
open JournalTerminal.KeyDecoder

/-- Compile-time proofs: ANSI CSI, Meta/Alt, and Emacs Ctrl key decoding. -/
example : decodeBytes [27, 91, 65] = .key .up :=
  rfl

example : decodeBytes [27, 91, 66] = .key .down :=
  rfl

example : decodeBytes [27, 91, 51, 126] = .key .delete :=
  rfl

example : decodeBytes [27, 91, 53, 126] = .key .pageUp :=
  rfl

example : decodeBytes [27, 91, 54, 126] = .key .pageDown :=
  rfl

example : decodeBytes [27, 120] = .key (.alt 'x') :=
  rfl

example : decodeBytes [27, 60] = .key (.alt '<') :=
  rfl

example : decodeBytes [27, 127] = .key .altBackspace :=
  rfl

example : decodeBytes [31] = .key (.ctrl '/') :=
  rfl

example : decodeBytes [27, 91, 90] = .key .backTab :=
  rfl

private def stripAnsi (s : String) : String :=
  Id.run do
    let mut out : List Char := []
    let mut inEsc := false
    let mut inCsi := false
    for c in s.toList do
      if inCsi then
        if c.toNat >= 0x40 && c.toNat <= 0x7E then
          inCsi := false
      else if inEsc then
        if c == '[' then
          inCsi := true
        inEsc := false
      else if c.toNat == 27 then
        inEsc := true
      else
        out := c :: out
    return String.ofList out.reverse

private def codecSuite : List (IO Bool) :=
  let frame := View.frame (sess (start .helix 40 120))
  let styled : Span := { text := "hi", style := { fg := some .cyan, bold := true } }
  let snapshot := Ansi.plain (View.frame (sess (start .helix)))
  [assertEq "decode Ctrl+C" (decodeBytes [3]) (.key (.ctrl 'c')),
    assertEq "decode Ctrl+H" (decodeBytes [8]) (.key (.ctrl 'h')),
    assertEq "decode Backspace (127)" (decodeBytes [127]) (.key .backspace),
    assertEq "decode Enter" (decodeBytes [13]) (.key .enter),
    assertEq "decode Alt+Up" (decodeBytes [27, 91, 49, 59, 51, 65]) (.key .altUp),
    assertEq "decode read timeout" (decodeFrom .ground [.timeout]) .idle,
    assertEq "decode end of input" (decodeFrom .ground [.eof]) .closed,
    assertEq "the FFI read codes map onto the decoder's inputs" ([65, 256, 257].map Input.ofCode)
      [.byte 65, .timeout, .eof],
    assertEq "a lone ESC becomes a key once the input falls silent" (decodeBytes [27]) (.key .esc),
    assertEq "ESC [ followed by silence is Alt+[" (decodeBytes [27, 91]) (.key (.alt '[')),
    assertEq "the decoder waits in the CSI state for the final byte" (step (.csi [49]) (.byte 59))
      (.csi [49, 59], none),
    assertEq "a finished key returns the decoder to the ground state"
      (step (.csi [49, 59, 51]) (.byte 65)) (.ground, some (.key .altUp)),
    assertEq "typed Hangul arrives as one character key" (decodeBytes [0xED, 0x95, 0x9C])
      (.key (.char '한')),
    assertEq "a UTF-8 sequence cut short is an unknown key" (decodeBytes [0xED, 0x95])
      (.key .unknown),
    assertEq "end of input in the middle of a key closes the stream"
      (decodeFrom .ground [.byte 27, .byte 91, .eof]) .closed,
    assertEq "decode UTF-8 Hangul" (decodeUtf8 [0xED, 0x95, 0x9C]) (some '한'),
    assertEq "decode UTF-8 two-byte sequence" (decodeUtf8 [0xC3, 0xA9]) (some 'é'),
    assertEq "decode UTF-8 four-byte sequence" (decodeUtf8 [0xF0, 0x9F, 0x98, 0x80]) (some '😀'),
    assertEq "decode UTF-8 rejects a truncated sequence" (decodeUtf8 [0xED, 0x95]) none,
    assertEq "decode UTF-8 rejects a bad continuation byte" (decodeUtf8 [0xC3, 0x41]) none,
    assertEq "decode UTF-8 rejects overlong 3-byte sequences (NUL/LF/ESC)"
      ([decodeUtf8 [0xE0, 0x80, 0x80], decodeUtf8 [0xE0, 0x80, 0x8A], decodeUtf8 [0xE0, 0x80, 0x9B],
        decodeUtf8 [0xE0, 0x80, 0xAF]])
      [none, none, none, none],
    assertEq "decode UTF-8 rejects overlong 4-byte sequences"
      ([decodeUtf8 [0xF0, 0x80, 0x80, 0x80], decodeUtf8 [0xF0, 0x80, 0x80, 0x8A]]) [none, none],
    assertEq "C1 control UTF-8 does not become a printable key" (decodeBytes [0xC2, 0x9B])
      (.key .unknown),
    assertEq "utf8Length of a Hangul lead byte" (utf8Length 0xED) 3,
    assertEq "Ansi leaves unstyled text untouched" (Ansi.encodeSpan { text := "hi" }) "hi",
    assertEq "Ansi wraps styled text in SGR codes" (Ansi.encodeSpan styled)
      (Ansi.csi "1m" ++ Ansi.csi "36m" ++ "hi" ++ Ansi.reset),
    assertEq "Ansi strips an escape sequence hidden in span text"
      (Ansi.encodeSpan { text := "a\x1b]0;title\x07b\x1b[2Jc" }) "a ]0;title b [2Jc",
    assertEq "Ansi strips C1 controls (the one-character CSI) and DEL"
      (Ansi.encodeSpan { text := s!"a{Char.ofNat 0x9B}2J{Char.ofNat 0x7F}b" }) "a 2J b",
    assertEq "Ansi strips Unicode BiDi overrides and line separators"
      (Ansi.encodeSpan
        {
          text :=
            s!"a{Char.ofNat 0x202E}b{Char.ofNat 0x2066}c{Char.ofNat 0x061C}d{Char.ofNat 0x2028}e" })
      "a b c d e",
    assertEq "Ansi keeps text that merely shares a UTF-8 lead byte with C1 or BiDi"
      (Ansi.encodeSpan { text := "· é ¿ … — •" }) "· é ¿ … — •",
    assertEq "a control or BiDi character stays one cell wide when replaced"
      (displayWidth (sanitize s!"a\x1b\t{Char.ofNat 0x202E}b"))
      (displayWidth s!"a\x1b\t{Char.ofNat 0x202E}b"),
    assertEq "Ansi encoding preserves the visible text"
      ((stripAnsi snapshot).splitOn "\n" |>.map String.length) (List.replicate 24 80),
    assertEq "Ansi encodes italic, underline and strike-through"
      (Ansi.styleCodes { italic := true, underline := true, strike := true })
      (Ansi.csi "3m" ++ Ansi.csi "4m" ++ Ansi.csi "9m"),
    assertTrue "Ansi.plain snapshot shows HELIX" ((snapshot.splitOn "HELIX · NOR").length > 1),
    assertTrue "Ansi.interactive omits clearToEndOfLine on full frame"
      (((Ansi.interactive frame).splitOn Ansi.clearToEndOfLine).length == 1),
    assertEq "Ansi.refresh sends nothing when the screen is already right"
      (Ansi.refresh (Ansi.encodeLines frame) (Ansi.encodeLines frame)) "",
    assertEq "Ansi.refresh draws every row on a cleared screen" (Ansi.refresh #[] #["a", "b"])
      (Ansi.moveTo 1 1 ++ "a" ++ Ansi.moveTo 2 1 ++ "b" ++ Ansi.moveTo 1 1),
    assertEq "Ansi.refresh sends only the rows that changed"
      (Ansi.refresh #["a", "b", "c"] #["a", "x", "c"]) (Ansi.moveTo 2 1 ++ "x" ++ Ansi.moveTo 1 1),
    assertEq "Ansi.refresh erases rows the frame no longer has" (Ansi.refresh #["a", "b"] #["a"])
      (Ansi.moveTo 2 1 ++ Ansi.clearToEndOfLine ++ Ansi.moveTo 1 1)]

private def colors : List Color :=
  [.black, .red, .green, .yellow, .blue, .magenta, .cyan, .white, .brightBlack, .brightBlue,
    .brightWhite]

private def bytes (codes : List Nat) : List UInt8 :=
  codes.map (·.toUInt8)

private def unitSuite : List (IO Bool) :=
  [assertEq "Ansi.fgCode: the SGR foreground codes" (colors.map Ansi.fgCode)
      ["30", "31", "32", "33", "34", "35", "36", "37", "90", "94", "97"],
    assertTrue "Ansi.bgCode is the foreground code plus ten"
      (colors.all fun color =>
        (Ansi.bgCode color).toNat? == (Ansi.fgCode color).toNat?.map (· + 10)),
    assertEq "Ansi.encodeLine styles only the spans that ask for it"
      (Ansi.encodeLine
        [{ text := "a" }, { text := "hi", style := { fg := some .cyan, bold := true } }])
      "a\x1b[1m\x1b[36mhi\x1b[0m",
    assertEq "Ansi.encodeLine of an empty line" (Ansi.encodeLine []) "",
    assertTrue "Ansi.encodeLine lets no escape character through from the text"
      !((Ansi.encodeLine [{ text := "a\x1b[2Jb" }, { text := "c\u009bd" }]).any fun c =>
          c == '\x1b' || c == '\u009b'),
    assertEq "decodeCsiByte reads arrows, Home, End and Shift+Tab"
      ((bytes [65, 66, 67, 68, 70, 72, 90]).map decodeCsiByte)
      [.up, .down, .right, .left, .endKey, .home, .backTab],
    assertEq "decodeCsiByte of another final byte" (decodeCsiByte 80) .unknown,
    assertEq "decodeCsiTilde reads the numbered keys"
      ((bytes [49, 55, 51, 52, 56, 53, 54]).map decodeCsiTilde)
      [.home, .home, .delete, .endKey, .endKey, .pageUp, .pageDown],
    assertEq "decodeCsiTilde of another number" (decodeCsiTilde 50) .unknown,
    assertEq "decodeCsiSeq reads a single final byte" (decodeCsiSeq (bytes [65])) .up,
    assertEq "decodeCsiSeq reads a tilde sequence" (decodeCsiSeq (bytes [51, 126])) .delete,
    assertEq "decodeCsiSeq reads Alt with an arrow"
      ([65, 66, 67, 68].map fun final => decodeCsiSeq (bytes [49, 59, 51, final]))
      [.altUp, .altDown, .alt 'f', .alt 'b'],
    assertEq "decodeCsiSeq reads Ctrl with Right and Left as word moves"
      ([67, 68].map fun final => decodeCsiSeq (bytes [49, 59, 53, final])) [.alt 'f', .alt 'b'],
    assertEq "decodeCsiSeq of something else"
      ([[], [49, 59, 50, 65], [49, 59, 53, 65], [65, 66]].map fun seq => decodeCsiSeq (bytes seq))
      [.unknown, .unknown, .unknown, .unknown],
    assertEq "decodeSs3Byte reads the keys of application mode"
      ((bytes [65, 72, 70, 80]).map decodeSs3Byte) [.up, .home, .endKey, .unknown],
    assertEq "decodeAltByte: Alt with Backspace, either code" ((bytes [127, 8]).map decodeAltByte)
      [.altBackspace, .altBackspace],
    assertEq "decodeAltByte: Alt with a printable character"
      ((bytes [32, 120, 126]).map decodeAltByte) [.alt ' ', .alt 'x', .alt '~'],
    assertEq "decodeAltByte: ESC ESC and what is not a key" ((bytes [27, 1, 200]).map decodeAltByte)
      [.esc, .unknown, .unknown],
    assertEq "decodeSingleByte: the keys with a name"
      ((bytes [13, 10, 9, 127, 27]).map decodeSingleByte) [.enter, .enter, .tab, .backspace, .esc],
    assertEq "decodeSingleByte: control characters" ((bytes [0, 1, 8, 26, 31]).map decodeSingleByte)
      [.ctrl ' ', .ctrl 'a', .ctrl 'h', .ctrl 'z', .ctrl '/'],
    assertEq "decodeSingleByte: printable ASCII" ((bytes [32, 65, 126]).map decodeSingleByte)
      [.char ' ', .char 'A', .char '~'],
    assertEq "decodeSingleByte: what is not a key on its own"
      ((bytes [28, 30, 128, 255]).map decodeSingleByte) [.unknown, .unknown, .unknown, .unknown],
    assertEq "isCsiFinal: the bytes 0x40 to 0x7E end a sequence"
      ((bytes [0x3F, 0x40, 65, 126, 127, 59, 49]).map isCsiFinal)
      [false, true, true, true, false, false, false]]

def suite : List (IO Bool) :=
  codecSuite ++ unitSuite

end Tests.TerminalSpec
