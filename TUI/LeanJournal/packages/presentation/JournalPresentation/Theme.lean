import JournalApplication.Machine.Preferences
import JournalPresentation.Frame

/-! Themes: the view is laid out once, in colours chosen for a dark background, and the
theme the user chose then decides what those colours become on the screen. -/

namespace JournalPresentation.Theming

open JournalApplication

/-- The background a theme paints; `none` leaves the terminal's own. -/
def canvas : Theme → Option Color
  | .system => none
  | .light => some .brightWhite
  | .dark => some .black

/-- The colour of text that asks for none; `none` leaves the terminal's own. -/
def ink : Theme → Option Color
  | .system => none
  | .light => some .black
  | .dark => some .white

/-- What a colour of the view becomes under a theme; `none` is the theme's `ink`.

The system theme knows nothing about the terminal's background, so the two whites, which
only read on a dark one, give way to the terminal's own text colour. The light theme
turns them black and swaps the colours too pale for a white background (yellow, cyan,
bright blue) for darker ones. The dark theme shows the view as it was laid out. -/
def recolour : Theme → Color → Option Color
  | .system, .white | .system, .brightWhite => none
  | .system, color => some color
  | .light, .white | .light, .brightWhite => none
  | .light, .yellow => some .red
  | .light, .cyan | .light, .brightBlue => some .blue
  | .light, color => some color
  | .dark, color => some color

/-- A style as a theme draws it: recoloured, on the theme's background. -/
def paintStyle (theme : Theme) (style : Style) : Style :=
  { style with
    fg := (style.fg.bind (recolour theme)) <|> ink theme
    bg := style.bg <|> canvas theme }

def paintLine (theme : Theme) (line : Line) : Line :=
  line.map fun span => { span with style := paintStyle theme span.style }

/-- A whole screen as a theme draws it. The system theme without anything to recolour
costs nothing extra on the terminal: unstyled spans stay unstyled. -/
def paint (theme : Theme) (lines : Array Line) : Array Line :=
  lines.map (paintLine theme)

end JournalPresentation.Theming
