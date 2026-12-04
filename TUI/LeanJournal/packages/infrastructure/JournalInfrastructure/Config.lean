import JournalApplication.Ports
import JournalInfrastructure.Storage

/-! Effectful access to the settings file, `config.toml`, kept in every settings
directory of this machine (the OneDrive one, so that the settings follow the user to
other devices, and the one under the home directory). The text of the file is
`JournalPersistence.SettingsFile`'s business. -/

namespace JournalInfrastructure.Config

open JournalApplication JournalPersistence

/-- The settings of the first directory of `dirs` that has a readable settings file; the
defaults when none has. -/
def load (dirs : List System.FilePath) : IO Preferences := do
  for dir in dirs do
    if let some text← Storage.readText dir SettingsFile.name SettingsFile.maxBytes then
      return SettingsFile.parse text
  return {}

/-- Store the settings in every directory of `dirs`, creating those that are missing.
Returns an error message naming each directory the file could not be written to. -/
def save (dirs : List System.FilePath) (preferences : Preferences) : IO (Option String) := do
  if dirs.isEmpty then
    return some SettingsFile.homeless
  let text := SettingsFile.render preferences
  let failures ←
    dirs.filterMapM fun dir => do
        let outcome ← Storage.writeText dir SettingsFile.name text
        return outcome.map fun error => ((dir / SettingsFile.name).toString, error)
  return SettingsFile.report failures

/-- The `Settings` port on the settings directories `dirs`. -/
def settings (dirs : List System.FilePath) : Settings IO where
  save := save dirs

end JournalInfrastructure.Config
