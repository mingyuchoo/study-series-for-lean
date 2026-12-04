import JournalDomain.Text

/-! Block identifiers: UUIDs as Logseq writes them into a block's `:id:` property. -/

namespace JournalDomain.Uuid

@[inline]
def isHexByte (b : UInt8) : Bool :=
  (48 ≤ b && b ≤ 57) || (97 ≤ b && b ≤ 102) || (65 ≤ b && b ≤ 70)

/-- Whether the 36 bytes starting at `start` in `s` have the shape of a UUID: 8-4-4-4-12
hexadecimal digits (zero allocation). -/
def isUuidAt (s : String) (start : Nat) : Bool :=
  let len := s.utf8ByteSize
  if len < start + 36 then false
  else
    Id.run do
      for idx in [0:36] do
        if h : start + idx < len then
          let b := Text.byteAt s (start + idx) h
          let ok := if idx == 8 || idx == 13 || idx == 18 || idx == 23 then b == 45 else isHexByte b
          if !ok then
            return false
      return true

/-- Whether `chars` has the shape of a UUID: 8-4-4-4-12 hexadecimal digits. -/
def isUuid (chars : List Char) : Bool :=
  let text := String.ofList chars
  text.utf8ByteSize == 36 && isUuidAt text 0

/-- One round of the SplitMix64 output function. -/
private def mix (z : UInt64) : UInt64 :=
  let z := (z ^^^ (z >>> 30)) * 0xBF58476D1CE4E5B9
  let z := (z ^^^ (z >>> 27)) * 0x94D049BB133111EB
  z ^^^ (z >>> 31)

/-- A version 4 UUID derived from the 128-bit `seed`, and the seed to use for the next one.
Pure: the caller supplies the entropy. -/
def generate (seed : Nat) : String × Nat :=
  let lo := UInt64.ofNat seed + 0x9E3779B97F4A7C15
  let hi := UInt64.ofNat (seed >>> 64) + 0xD1B54A32D192ED03
  let a := (mix lo &&& 0xFFFFFFFFFFFF0FFF) ||| 0x4000
  let b := (mix (hi ^^^ mix lo) &&& 0x3FFFFFFFFFFFFFFF) ||| 0x8000000000000000
  let digits := (Text.hex 16 a.toNat ++ Text.hex 16 b.toNat).toList
  let group (start len : Nat) : String := String.ofList ((digits.drop start).take len)
  (String.intercalate "-" [group 0 8, group 8 4, group 12 4, group 16 4, group 20 12],
    (hi.toNat <<< 64) + lo.toNat)

end JournalDomain.Uuid
