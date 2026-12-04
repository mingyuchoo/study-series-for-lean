import JournalPersistence
import Tests.Harness

/-! Persistence: the pure storage protocol (graph paths, the settings file, the backup plan). -/

namespace Tests.PersistenceSpec

open JournalApplication JournalDomain JournalPersistence

private def pathSuite : List (IO Bool) :=
  [assertTrue "a journal file is a graph path" (GraphPath.accepts "journals/2026_12_03.org"),
    assertTrue "a page file is a graph path" (GraphPath.accepts "pages/Groceries.org"),
    assertTrue "a namespaced page stays inside pages/"
      (GraphPath.accepts (PageId.named "../../etc/passwd").path),
    assertTrue "a directory outside the layout is refused" (!GraphPath.accepts "notes/ignored.org"),
    assertTrue "a path that climbs out of the graph is refused"
      (!GraphPath.accepts "pages/../../escape.org"),
    assertTrue "an absolute path is refused" (!GraphPath.accepts "/etc/passwd.org"),
    assertTrue "a backslash (the Windows separator) is refused"
      (!GraphPath.accepts (PageId.named "..\\..\\escape").path),
    assertTrue "a colon (Windows drive / ADS) is refused"
      (!GraphPath.accepts (PageId.named "C:escape").path),
    assertTrue "a Windows reserved device name is refused"
      (!GraphPath.accepts (PageId.named "CON").path &&
        !GraphPath.accepts (PageId.named "nul").path &&
        !GraphPath.accepts (PageId.named "COM1").path),
    assertTrue "a NUL in the page name is refused"
      (!GraphPath.accepts (PageId.named "a\x00b").path),
    assertTrue "a C1 control character in the page name is refused"
      (!GraphPath.accepts (PageId.named s!"a{Char.ofNat 0x9B}b").path),
    assertTrue "an overlong filename is refused"
      (!GraphPath.accepts ("pages/" ++ "".pushn 'a' 252 ++ ".org")),
    assertTrue "an empty page name is refused" (!GraphPath.accepts (PageId.named "").path),
    assertTrue "a file that is not .org is refused" (!GraphPath.accepts "pages/run.sh"),
    assertEq "a checked path remembers its folder and file"
      (GraphPath.parse? "journals/2026_12_03.org")
      (some { folder := .journals, file := "2026_12_03.org" }),
    assertEq "a checked path is written back as it was read"
      ((GraphPath.parse? "pages/Groceries.org").map (·.relative)) (some "pages/Groceries.org"),
    assertEq "the folders of a graph are read journals first" (Folder.all.map (·.name))
      ["journals", "pages"]]

private def settingsSuite : List (IO Bool) :=
  [assertEq "the settings file round-trips every combination"
      ([Language.english, .korean].flatMap fun language =>
        [Theme.system, .light, .dark].map fun theme =>
          let prefs : Preferences := { language, theme }
          SettingsFile.parse (SettingsFile.render prefs) == prefs)
      (List.replicate 6 true),
    assertEq "the settings file is read leniently"
      (SettingsFile.parse
        "# mine\r\n  theme='dark'   # at night\r\nlanguage = ko\nfont = \"big\"\n[other]\ntheme = \"light\"\n")
      { language := .korean, theme := .dark },
    assertEq "values that are not understood leave the defaults"
      (SettingsFile.parse "language = \"tlh\"\ntheme = 7\nnonsense\n") {},
    assertEq "an empty settings file means the defaults" (SettingsFile.parse "") {},
    assertEq "saving everywhere without a failure reports nothing" (SettingsFile.report []) none,
    assertEq "every file that could not be written is named"
      (SettingsFile.report [("/a/config.toml", "denied"), ("/b/config.toml", "full")])
      (some "/a/config.toml: denied; /b/config.toml: full")]

private def mirrorSuite : List (IO Bool) :=
  let source := [("pages/New.org", "* new\n"), ("journals/2026_12_04.org", "* today\n")]
  [assertEq "an empty backup lacks every file" (Mirror.plan source []) source,
    assertEq "a backup that is up to date lacks nothing" (Mirror.plan source source) [],
    assertEq "only new and changed files are copied"
      (Mirror.plan source [("journals/2026_12_04.org", "* stale\n"), ("pages/New.org", "* new\n")])
      [("journals/2026_12_04.org", "* today\n")],
    assertEq "a file only the backup has is left alone"
      (Mirror.plan [] [("pages/Gone.org", "* kept\n")]) []]

private def fileNameSuite : List (IO Bool) :=
  let named (stemBytes : Nat) : String := "".pushn 'a' stemBytes ++ ".org"
  [assertEq "GraphPath.isSafeFile takes page files"
      (["a.org", "한글.org", "2026_12_03.org", "console.org"].map GraphPath.isSafeFile)
      [true, true, true, true],
    assertEq "GraphPath.isSafeFile wants a stem and the extension"
      ([".org", "a.md", "a", ""].map GraphPath.isSafeFile) [false, false, false, false],
    assertEq "GraphPath.isSafeFile turns Windows device names away, in any case"
      (["CON.org", "nul.org", "Com1.org", "lpt9.txt.org"].map GraphPath.isSafeFile)
      [false, false, false, false],
    assertEq "GraphPath.isSafeFile turns unsafe characters away"
      (["a:b.org", "a\\b.org", "a\x00.org", "a\nb.org", "a\x7f.org", "a\u0085.org"].map
        GraphPath.isSafeFile)
      (List.replicate 6 false),
    assertEq "GraphPath.isSafeFile stops at 255 bytes"
      (GraphPath.isSafeFile (named 251), GraphPath.isSafeFile (named 252)) (true, false),
    assertEq "Mirror.failure names the file and the error"
      (Mirror.failure "pages/a.org" "disk full") "pages/a.org: disk full"]

def suite : List (IO Bool) :=
  pathSuite ++ settingsSuite ++ mirrorSuite ++ fileNameSuite

end Tests.PersistenceSpec
