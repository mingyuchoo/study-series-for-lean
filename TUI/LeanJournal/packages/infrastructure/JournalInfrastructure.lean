-- Root of the `JournalInfrastructure` library: the effectful adapters (the only `IO` layer),
-- one per application port: `Terminal` (`Console`), `Host` (`Oracle`), `Storage` (`Vault`),
-- `Config` (`Settings`; it brings `Storage` in).
import JournalInfrastructure.Config
import JournalInfrastructure.Host
import JournalInfrastructure.Terminal
