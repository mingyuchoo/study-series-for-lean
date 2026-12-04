/-! What the user chose about how the application looks and speaks. Kept between runs by
the `Settings` port; how they are written down is not known here. -/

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

end JournalApplication
