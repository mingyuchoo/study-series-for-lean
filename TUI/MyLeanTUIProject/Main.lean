import MyLeanTUIProject

open MyLeanTUIProject

def main (args : List String) : IO Unit := do
  if args.contains "--snapshot" then
    let (rows, cols) ← Terminal.getSize
    IO.println (App.renderPlain (App.AppState.initial rows cols))
    return
  if ← Terminal.isTty then
    App.runInteractive
  else
    let (rows, cols) ← Terminal.getSize
    IO.println (App.renderPlain (App.AppState.initial rows cols))
    IO.println ""
    IO.println "[MyLeanTUIProject] Non-interactive terminal detected; showing static preview."
    IO.println "Run in an interactive terminal for full keyboard TUI mode."
