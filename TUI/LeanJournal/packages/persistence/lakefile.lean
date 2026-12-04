import Lake

open Lake DSL

/-- Interface-adapter layer: the pure storage protocol (which paths are files of the graph,
settings ↔ `config.toml` text, what a backup still lacks). -/
package JournalPersistence

require JournalApplication from ".." / "application"

@[default_target] lean_lib JournalPersistence
