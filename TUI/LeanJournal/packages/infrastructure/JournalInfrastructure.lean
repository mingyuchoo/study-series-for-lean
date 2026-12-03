-- Root of the `JournalInfrastructure` library: the effectful adapters (the only `IO` layer),
-- one per application port: `Terminal` (`Console`), `Host` (`Oracle`), `Storage` (`Vault`).
import JournalInfrastructure.Host
import JournalInfrastructure.Storage
import JournalInfrastructure.Terminal
