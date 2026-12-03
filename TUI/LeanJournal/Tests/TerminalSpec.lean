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

def suite : List (IO Bool) :=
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

end Tests.TerminalSpec
