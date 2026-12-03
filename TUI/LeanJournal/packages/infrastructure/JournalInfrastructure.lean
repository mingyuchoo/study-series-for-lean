-- Root of the `JournalInfrastructure` library: the effectful adapters (the only `IO` layer).
-- `Terminal` (the `Ports IO` adapter) transitively brings in `Tty`, `Storage` and `Host`.
import JournalInfrastructure.Terminal
