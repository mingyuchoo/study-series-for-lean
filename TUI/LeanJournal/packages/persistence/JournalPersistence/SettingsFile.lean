import JournalApplication.Machine.Preferences

/-! The settings file, `config.toml`: its name, its size limit and its text, purely. -/

namespace JournalPersistence.SettingsFile

open JournalApplication

/-- Name of the settings file inside a settings directory. -/
def name : String :=
  "config.toml"

/-- Largest settings file read (64 KiB): it holds a handful of lines. -/
def maxBytes : UInt64 :=
  64 * 1024

/-- The settings as the text of `config.toml`. -/
def render (p : Preferences) : String :=
  String.intercalate "\n"
    ["# LeanJournal settings. Change them inside the application with",
      "# `lang <en|ko>` and `theme <system|light|dark>` on the command line.",
      s!"language = \"{p.language.code}\"", s!"theme = \"{p.theme.name}\"", ""]

/-- A TOML value as plain text: the content of a quoted string, or a bare word up to a
trailing comment. -/
private def valueText (raw : String) : String :=
  let chars := raw.trimAscii.toString.toList
  match chars with
  | quote :: rest =>
    if quote == '"' || quote == '\'' then String.ofList (rest.takeWhile (· != quote))
    else (String.ofList (chars.takeWhile (· != '#'))).trimAscii.toString
  | [] => ""

/-- Read one line of the file into the settings read so far. -/
private def readLine (prefs : Preferences) (line : String) : Preferences :=
  match line.splitOn "=" with
  | key :: value :: _ =>
    match key.trimAscii.toString with
    | "language" =>
      match Language.parse? (valueText value) with
      | some language => { prefs with language }
      | none => prefs
    | "theme" =>
      match Theme.parse? (valueText value) with
      | some theme => { prefs with theme }
      | none => prefs
    | _ => prefs
  | _ => prefs

/-- Read the settings from the text of `config.toml`. Lenient, as the file may have been
edited by hand or written by a newer version: only the top-level keys `language` and
`theme` are looked at (keys below a `[table]` header are not top-level settings), and a
value that is missing or not understood leaves the default. -/
def parse (text : String) : Preferences :=
  ((text.splitOn "\n").map (·.trimAscii.toString)).takeWhile (!·.startsWith "[") |>.foldl readLine
    {}

/-- What to tell the user after saving to several directories: nothing when every write
succeeded, else each `(file, error)` that failed. -/
def report (failures : List (String × String)) : Option String :=
  if failures.isEmpty then none
  else some (String.intercalate "; " (failures.map fun (file, error) => s!"{file}: {error}"))

/-- The error for a machine with no directory to keep settings in. -/
def homeless : String :=
  "no home directory is known"

end JournalPersistence.SettingsFile
