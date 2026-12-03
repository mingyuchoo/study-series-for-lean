/-! What the user chose about how the application looks and speaks. Kept between runs in
`config.toml`; the text of that file is produced and read here, purely. -/

namespace JournalApplication

/-- The language the user interface is worded in. -/
inductive Language where
  | english
  | korean
  deriving Repr, BEq, DecidableEq

namespace Language

/-- The code a language is stored and typed as. -/
def code : Language → String
  | .english => "en"
  | .korean => "ko"

/-- The language's name, in the language itself. -/
def label : Language → String
  | .english => "English"
  | .korean => "한국어"

/-- Switch between English and Korean. -/
def toggle : Language → Language
  | .english => .korean
  | .korean => .english

/-- Parse a language from the settings file, a CLI flag or command input. -/
def parse? (raw : String) : Option Language :=
  match raw.trimAscii.toString.toLower with
  | "en" | "english" | "영어" => some .english
  | "ko" | "kr" | "korean" | "한국어" | "한글" => some .korean
  | _ => none

end Language

/-- The colours the user interface is drawn in. -/
inductive Theme where
  /-- The terminal's own background and text colours. -/
  | system
  /-- Dark text on a light background, whatever the terminal is set to. -/
  | light
  /-- Light text on a dark background, whatever the terminal is set to. -/
  | dark
  deriving Repr, BEq, DecidableEq

namespace Theme

/-- The name a theme is stored and typed as. -/
def name : Theme → String
  | .system => "system"
  | .light => "light"
  | .dark => "dark"

/-- The theme after this one: system → light → dark → system. -/
def next : Theme → Theme
  | .system => .light
  | .light => .dark
  | .dark => .system

/-- Parse a theme from the settings file, a CLI flag or command input. -/
def parse? (raw : String) : Option Theme :=
  match raw.trimAscii.toString.toLower with
  | "system" | "auto" | "default" | "시스템" => some .system
  | "light" | "라이트" => some .light
  | "dark" | "다크" => some .dark
  | _ => none

end Theme

/-- The user's settings. -/
structure Preferences where
  language : Language := .english
  theme : Theme := .system
  deriving Repr, BEq, DecidableEq

namespace Preferences

/-- The settings as the text of `config.toml`. -/
def toToml (p : Preferences) : String :=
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

/-- Read the settings from the text of `config.toml`. Lenient, as the file may have been
edited by hand or written by a newer version: only the top-level keys `language` and
`theme` are looked at, and a value that is missing or not understood leaves the default. -/
def ofToml (text : String) : Preferences :=
  Id.run do
    let mut prefs : Preferences := {}
    for raw in text.splitOn "\n" do
      let line := raw.trimAscii.toString
      -- Keys below a `[table]` header are not top-level settings.
      if line.startsWith "[" then
        break
      if let key :: value :: _ := line.splitOn "=" then
        match key.trimAscii.toString with
        | "language" =>
          if let some language := Language.parse? (valueText value) then
            prefs := { prefs with language }
        | "theme" =>
          if let some theme := Theme.parse? (valueText value) then
            prefs := { prefs with theme }
        | _ =>
          pure ()
    return prefs

end Preferences

end JournalApplication
