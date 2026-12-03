import JournalApplication.Ports

/-! Effectful access to the host system: the local clock and the random source. -/

namespace JournalInfrastructure.Host

open JournalApplication JournalDomain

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

/-- The `Oracle` port on the host system. -/
def oracle : Oracle IO where
  today := today
  entropy := entropy

end JournalInfrastructure.Host
