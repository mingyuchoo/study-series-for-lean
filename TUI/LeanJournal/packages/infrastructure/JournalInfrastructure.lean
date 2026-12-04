-- Root of the `JournalInfrastructure` library: the effectful adapters (the only `IO` layer),
-- one per application port: `Terminal` (`Console`), `Host` (`Oracle`), `Storage` (`Vault`),
-- `Config` (`Settings`; it brings `Storage` in). `Probe` looks at the machine at start-up.
import JournalInfrastructure.Config
import JournalInfrastructure.Host
import JournalInfrastructure.Probe
import JournalInfrastructure.Terminal
