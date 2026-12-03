-- Root of the `JournalInfrastructure` library: terminal adapters (the only effectful layer).
-- `Terminal` (the `Ports IO` adapter) transitively brings in `Tty`, `KeyDecoder` and `Ansi`.
import JournalInfrastructure.Terminal
