-- Root of the `TodoInfrastructure` library: terminal adapters (the only effectful layer).
-- `Terminal` (the `Ports IO` adapter) transitively brings in `Tty`, `KeyDecoder` and `Ansi`.
import TodoInfrastructure.Terminal
