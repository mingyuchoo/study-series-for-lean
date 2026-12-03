import JournalApplication.Ports
import JournalInfrastructure.Storage

/-! Effectful access to the settings file, `config.toml`, kept in every settings
directory of this machine (the OneDrive one, so that the settings follow the user to
other devices, and the one under the home directory). -/

namespace JournalInfrastructure.Config

open JournalApplication

/-- Name of the settings file inside a settings directory. -/
def fileName : String :=
  "config.toml"

/-- Largest settings file read (64 KiB): it holds a handful of lines. -/
def maxFileBytes : UInt64 :=
  64 * 1024

/-- The settings of the first directory of `dirs` that has a readable settings file; the
defaults when none has. -/
def load (dirs : List System.FilePath) : IO Preferences := do
  for dir in dirs do
    if let some text← Storage.readText dir fileName maxFileBytes then
      return Preferences.ofToml text
  return {}

/-- Store the settings in every directory of `dirs`, creating those that are missing.
Returns an error message naming each directory the file could not be written to. -/
def save (dirs : List System.FilePath) (preferences : Preferences) : IO (Option String) := do
  if dirs.isEmpty then
    return some "no home directory is known"
  let mut errors : Array String := #[]
  for dir in dirs do
    if let some error← Storage.writeText dir fileName preferences.toToml then
      errors := errors.push s!"{dir / fileName}: {error}"
  return if errors.isEmpty then none else some (String.intercalate "; " errors.toList)

/-- The `Settings` port on the settings directories `dirs`. -/
def settings (dirs : List System.FilePath) : Settings IO where
  save := save dirs

end JournalInfrastructure.Config
