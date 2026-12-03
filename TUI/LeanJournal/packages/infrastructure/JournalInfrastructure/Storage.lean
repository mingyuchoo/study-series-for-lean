import JournalDomain

/-! Effectful access to the graph directory (Logseq layout: `journals/` and `pages/`)
and to the system clock. -/

namespace JournalInfrastructure.Storage

open JournalDomain

/-- Returns today's local date packed as `(year << 16) | (month << 8) | day`. -/
@[extern "lean_clock_local_date"]
opaque localDatePacked : IO UInt64

/-- Today's date in the local time zone. -/
def today : IO Date := do
  let packed := (← localDatePacked).toNat
  return { year := packed >>> 16, month := (packed >>> 8) % 256, day := packed % 256 }

/-- 128 random bits from the operating system (the clock, should that fail). -/
def entropy : IO Nat := do
  try
    let bytes ← IO.getRandomBytes 16
    return bytes.foldl (fun acc byte => acc * 256 + byte.toNat) 0
  catch _ =>
    IO.monoNanosNow

/-- Every readable `.org` file under `journals/` and `pages/`, as
`(graph-relative path, text)`. Missing directories simply contribute nothing. -/
def readGraph (root : System.FilePath) : IO (List (String × String)) := do
  let mut files : Array (String × String) := #[]
  for dir in ["journals", "pages"] do
    let path := root / dir
    if ← path.isDir then
      for entry in ← path.readDir do
        if entry.path.extension == some "org" then
          try
            let text ← IO.FS.readFile entry.path
            files := files.push (s!"{dir}/{entry.fileName}", text)
          catch _ =>
            pure ()
  return files.toList

/-- Write `text` to a graph-relative path, creating directories as needed. The text goes
to a temporary file first and is then renamed, so a failed write cannot truncate the
original. Returns an error message on failure. -/
def writeFile (root : System.FilePath) (relative : String) (text : String) : IO (Option String) :=
  do
  try
    let path := root / relative
    if let some parent := path.parent then
      IO.FS.createDirAll parent
    let temporary : System.FilePath := path.toString ++ ".tmp"
    IO.FS.writeFile temporary text
    IO.FS.rename temporary path
    return none
  catch error =>
    return some (toString error)

end JournalInfrastructure.Storage
