/-! Small pure text helpers shared by the domain model. -/

namespace JournalDomain.Text

/-- Trim ASCII whitespace from both ends. -/
def trim (s : String) : String :=
  s.trimAscii.toString

/-- Offset of the first occurrence of `needle` in `hay`. -/
def findSub (hay needle : List Char) : Option Nat :=
  go hay 0
where go : List Char → Nat → Option Nat
    | [], n => if needle.isEmpty then some n else none
    | c :: rest, n => if needle.isPrefixOf (c :: rest) then some n else go rest (n + 1)

/-- Whether `needle` occurs in `hay`. -/
def isInfix (hay needle : String) : Bool :=
  (findSub hay.toList needle.toList).isSome

/-- Case-insensitive (ASCII) containment. -/
def isInfixFold (hay needle : String) : Bool :=
  isInfix hay.toLower needle.toLower

/-- Whether `text` begins with `pre`. -/
def hasPrefix (text pre : String) : Bool :=
  pre.toList.isPrefixOf text.toList

/-- Left-pad a number with zeros to `width` digits. -/
def padNat (width n : Nat) : String :=
  let digits := toString n
  String.ofList (List.replicate (width - digits.length) '0') ++ digits

end JournalDomain.Text
