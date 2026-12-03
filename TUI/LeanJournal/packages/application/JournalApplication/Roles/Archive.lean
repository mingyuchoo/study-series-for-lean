import JournalApplication.Data.Library

namespace JournalApplication

open JournalDomain

/-- Role: the keeper of the graph's pages, as a use case sees it. Played by `Library`. -/
class Archive (α : Type) where
  /-- The page `id` as currently held (a blank one if it does not exist yet). -/
  fetch : PageId → α → Document
  /-- Pages whose content differs from what is on disk. -/
  unsaved : α → Array Document
  /-- Record that `page` is now what the file of `id` contains. -/
  settle : PageId → Page → α → α

instance : Archive Library where
  fetch id library := library.get id
  unsaved library := library.dirtyDocs
  settle id page library := library.markSaved id page

end JournalApplication
