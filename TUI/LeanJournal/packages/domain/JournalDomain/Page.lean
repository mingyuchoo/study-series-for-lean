import JournalDomain.Block

namespace JournalDomain

/-- Where something goes relative to a block: in front of it, or behind its subtree. -/
inductive Side where
  | before
  | after
  deriving Repr, BEq, DecidableEq

/-- Aggregate root: one Org file as an outline. Blocks are stored flat, in file order;
a block's subtree is the run of following blocks with a deeper level. Every operation is
a total pure function; positional operations return `none` when they do not apply. -/
structure Page where
  /-- Lines before the first heading (`#+TITLE:` and the like), kept verbatim. -/
  preamble : List String := []
  blocks : Array Block := #[]
  deriving Repr, BEq, DecidableEq, Inhabited

namespace Page

def size (p : Page) : Nat :=
  p.blocks.size

/-- Nothing worth writing to disk. -/
def isBlank (p : Page) : Bool :=
  p.blocks.isEmpty && p.preamble.isEmpty

def get? (p : Page) (idx : Nat) : Option Block :=
  p.blocks[idx]?

/-- Level of the block at `idx` (`0` when there is none). -/
def levelAt (p : Page) (idx : Nat) : Nat :=
  ((p.get? idx).map (·.level)).getD 0

/-- Index just past the subtree rooted at `idx`. -/
def subtreeEnd (p : Page) (idx : Nat) : Nat :=
  Id.run do
    let level := p.levelAt idx
    let mut stop := p.size
    for j in [idx + 1:p.size] do
      if p.levelAt j ≤ level then
        stop := j
        break
    return stop

def slice (p : Page) (start stop : Nat) : Array Block :=
  p.blocks.extract start stop

/-- The block at `idx` together with its descendants. -/
def subtree (p : Page) (idx : Nat) : Array Block :=
  p.slice idx (p.subtreeEnd idx)

/-- Replace the blocks in `[start, stop)` with `replacement`. -/
def splice (p : Page) (start stop : Nat) (replacement : Array Block) : Page :=
  { p with blocks := p.blocks.extract 0 start ++ replacement ++ p.blocks.extract stop p.size }

def modify (p : Page) (idx : Nat) (f : Block → Block) : Page :=
  { p with blocks := p.blocks.modify idx f }

private def mapRange (p : Page) (start stop : Nat) (f : Block → Block) : Page :=
  let hi := min stop p.size
  Id.run do
    let mut blocks := p.blocks
    for i in [start:hi] do
      blocks := blocks.modify i f
    return { p with blocks }

def hasChildren (p : Page) (idx : Nat) : Bool :=
  idx < p.size && p.levelAt (idx + 1) > p.levelAt idx

/-- Indices of the blocks not hidden inside a collapsed ancestor, in order. -/
def visible (p : Page) : Array Nat :=
  Id.run do
    let mut out : Array Nat := #[]
    let mut hideBelow : Option Nat := none
    let mut idx := 0
    for block in p.blocks do
      let hidden :=
        match hideBelow with
        | some level => block.level > level
        | none => false
      if !hidden then
        out := out.push idx
        hideBelow := if block.collapsed then some block.level else none
      idx := idx + 1
    return out

/-! ### Visibility around one block

The questions asked on every key press and every frame — is this block folded away, which
blocks are shown next to it — are answered here by looking at the neighbourhood of the
block only, so that their cost does not grow with the length of the page. They rely on
block levels being at least `1`, as parsing and every editing operation keep them. -/

/-- The block that folds the block at `idx` away: its outermost folded ancestor. `none`
when the block is shown (or does not exist). Walks back through the ancestors only, and
stops at the top-level one. -/
def foldedInto? (p : Page) (idx : Nat) : Option Nat :=
  Id.run do
    let mut floor := p.levelAt idx
    let mut found : Option Nat := none
    for k in [0:idx] do
      if floor ≤ 1 then
        break
      if let some block := p.blocks[idx - 1 - k]? then
        if block.level < floor then
          floor := block.level
          if block.collapsed then
            found := some (idx - 1 - k)
    return found

/-- Whether the block at `idx` exists and is not folded away. -/
def isShown (p : Page) (idx : Nat) : Bool :=
  idx < p.size && (p.foldedInto? idx).isNone

/-- The last block at or before `idx` that is never folded away: a top-level block, or
the first block of the page. -/
private def anchorAt (p : Page) (idx : Nat) : Nat :=
  Id.run do
    for k in [0:idx] do
      if p.levelAt (idx - k) ≤ 1 then
        return idx - k
    return 0

/-- The shown blocks in `[start, stop)`, given that the block at `start` is shown. -/
private def shownIn (p : Page) (start stop : Nat) : Array Nat :=
  Id.run do
    let mut out : Array Nat := #[]
    let mut hideBelow : Option Nat := none
    for idx in [start:min stop p.size] do
      if let some block := p.blocks[idx]? then
        let hidden :=
          match hideBelow with
          | some level => block.level > level
          | none => false
        if !hidden then
          out := out.push idx
          hideBelow := if block.collapsed then some block.level else none
    return out

/-- The block at `idx`, which has to be shown, followed by up to `limit` shown blocks
after it. -/
def shownFrom (p : Page) (idx limit : Nat) : Array Nat :=
  Id.run do
    let mut out : Array Nat := #[idx]
    let mut hideBelow : Option Nat :=
      if ((p.get? idx).map Block.collapsed).getD false then some (p.levelAt idx) else none
    for next in [idx + 1:p.size] do
      if out.size > limit then
        break
      if let some block := p.blocks[next]? then
        let hidden :=
          match hideBelow with
          | some level => block.level > level
          | none => false
        if !hidden then
          out := out.push next
          hideBelow := if block.collapsed then some block.level else none
    return out

/-- Up to `limit` shown blocks before the block at `idx` (which has to be shown), the
nearest ones, in page order. Reads the page one top-level subtree at a time, going back
only as far as it takes. -/
def shownBefore (p : Page) (idx limit : Nat) : Array Nat :=
  Id.run do
    let mut chunks : List (Array Nat) := []
    let mut got := 0
    let mut stop := min idx p.size
    for _ in [0:idx] do
      if stop == 0 || got ≥ limit then
        break
      let start := p.anchorAt (stop - 1)
      let chunk := p.shownIn start stop
      chunks := chunk :: chunks
      got := got + chunk.size
      stop := start
    let all := chunks.foldl (· ++ ·) #[]
    return all.extract (all.size - limit) all.size

/-- The closest earlier block on the same level, unless a shallower block comes first. -/
def prevSibling? (p : Page) (idx : Nat) : Option Nat :=
  Id.run do
    let level := p.levelAt idx
    for k in [0:idx] do
      let j := idx - 1 - k
      let other := p.levelAt j
      if other < level then
        return none
      if other == level then
        return some j
    return none

/-- Index of the block whose `:id:` property is `id` (ignoring case). -/
def findId? (p : Page) (id : String) : Option Nat :=
  let target := id.toSlice
  p.blocks.findIdx? fun block => block.id?.any fun bid => bid.toSlice.eqIgnoreAsciiCase target

/-- Count blocks whose workflow keyword is still open. -/
def openCount (p : Page) : Nat :=
  p.blocks.foldl (fun acc block => if block.isOpen then acc + 1 else acc) 0

/-! ### Editing -/

/-- Shift `blocks` so that the first one sits on level `target`. -/
def relevel (blocks : Array Block) (target : Nat) : Array Block :=
  match blocks[0]? with
  | none => blocks
  | some root =>
    blocks.map fun block => { block with level := max 1 (block.level + target - root.level) }

/-- Insert `blocks` as a sibling on the given `side` of the block at `idx` (`after` means
behind its whole subtree); returns the page and the index of the first inserted block. -/
def insertNear (p : Page) (side : Side) (idx : Nat) (blocks : Array Block) : Page × Nat :=
  if idx < p.size then
    let pos :=
      match side with
      | .after => p.subtreeEnd idx
      | .before => idx
    (p.splice pos pos (relevel blocks (p.levelAt idx)), pos)
  else (p.splice p.size p.size (relevel blocks 1), p.size)

/-- Remove the subtree at `idx`; returns the removed blocks and the remaining page. -/
def remove (p : Page) (idx : Nat) : Option (Array Block × Page) :=
  if idx < p.size then
    let stop := p.subtreeEnd idx
    some (p.slice idx stop, p.splice idx stop #[])
  else none

/-- Make the subtree at `idx` a child of its previous sibling. -/
def indent (p : Page) (idx : Nat) : Option Page :=
  if idx == 0 || idx ≥ p.size || p.levelAt (idx - 1) < p.levelAt idx then none
  else
    let shifted :=
      p.mapRange idx (p.subtreeEnd idx) fun block => { block with level := block.level + 1 }
    match p.prevSibling? idx with
    | some parent => some (shifted.modify parent (·.setCollapsed false))
    | none => some shifted

/-- Move the subtree at `idx` one level out. -/
def outdent (p : Page) (idx : Nat) : Option Page :=
  if idx < p.size && p.levelAt idx > 1 then
    some (p.mapRange idx (p.subtreeEnd idx) fun block => { block with level := block.level - 1 })
  else none

/-- Swap the subtree at `idx` with its previous sibling; returns its new index. -/
def moveUp (p : Page) (idx : Nat) : Option (Page × Nat) :=
  if idx < p.size then
    (p.prevSibling? idx).map fun sibling =>
      let stop := p.subtreeEnd idx
      (p.splice sibling stop (p.slice idx stop ++ p.slice sibling idx), sibling)
  else none

/-- Swap the subtree at `idx` with its next sibling; returns its new index. -/
def moveDown (p : Page) (idx : Nat) : Option (Page × Nat) :=
  let next := p.subtreeEnd idx
  if idx < p.size && next < p.size && p.levelAt next == p.levelAt idx then
    let stop := p.subtreeEnd next
    some (p.splice idx stop (p.slice next stop ++ p.slice idx next), idx + (stop - next))
  else none

/-- Fold or unfold the block at `idx`; `none` when it has no children. -/
def toggleFold (p : Page) (idx : Nat) : Option Page :=
  if p.hasChildren idx then some (p.modify idx fun block => block.setCollapsed !block.collapsed)
  else none

end Page

end JournalDomain
