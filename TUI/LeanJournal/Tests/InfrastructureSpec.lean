import JournalInfrastructure
import Tests.Harness

/-! Infrastructure (pure parts only): which paths the storage adapter agrees to write. -/

namespace Tests.InfrastructureSpec

open JournalDomain JournalInfrastructure

def suite : List (IO Bool) :=
  [assertTrue "a journal file is a graph path" (Storage.isGraphPath "journals/2026_12_03.org"),
    assertTrue "a page file is a graph path" (Storage.isGraphPath "pages/Groceries.org"),
    assertTrue "a namespaced page stays inside pages/"
      (Storage.isGraphPath (PageId.named "../../etc/passwd").path),
    assertTrue "a directory outside the layout is refused"
      (!Storage.isGraphPath "notes/ignored.org"),
    assertTrue "a path that climbs out of the graph is refused"
      (!Storage.isGraphPath "pages/../../escape.org"),
    assertTrue "an absolute path is refused" (!Storage.isGraphPath "/etc/passwd.org"),
    assertTrue "a backslash (the Windows separator) is refused"
      (!Storage.isGraphPath (PageId.named "..\\..\\escape").path),
    assertTrue "a NUL in the page name is refused"
      (!Storage.isGraphPath (PageId.named "a\x00b").path),
    assertTrue "an empty page name is refused" (!Storage.isGraphPath (PageId.named "").path),
    assertTrue "a file that is not .org is refused" (!Storage.isGraphPath "pages/run.sh")]

end Tests.InfrastructureSpec
