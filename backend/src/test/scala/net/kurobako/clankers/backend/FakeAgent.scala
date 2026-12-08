package net.kurobako.clankers.backend

import cats.effect.IO
import fs2.io.file.Path
import net.kurobako.clankers.shared.*

object FakeAgent {
  def forProvider(provider: Provider): Agent = FakeAgent(Store.agentFor(provider))

  class CodexAt(binary: Option[Path]) extends CodexAgent {
    override def resolveBinary(): Option[Path] = binary
  }

  class CommandCodeAt(binary: Option[Path]) extends CommandCodeAgent {
    override def resolveBinary(): Option[Path] = binary
  }
}

class FakeAgent(real: Agent, discover: IO[List[Agent.PoolUsage]] = IO.pure(Nil)) extends Agent {
  import Agent.*

  override def provider: Provider                                          = real.provider
  override def title: String                                               = real.title
  override def binaryName: String                                          = real.binaryName
  override def defaultModel: String                                        = real.defaultModel
  override def seedPools(account: Account): List[QuotaPool]                = real.seedPools(account)
  override def resolveBinary(): Option[Path]                               = None
  override def configDir(profileDir: Path): Path                           = real.configDir(profileDir)
  override protected def profileEnv(profileDir: Path): Map[String, String] = Map.empty

  override def getAuthStatus(account: Account, profileDir: Path): IO[AuthStatusResponse] =
    IO.pure(
      AuthStatusResponse(
        accountId = account.id,
        provider = account.provider,
        loggedIn = false,
        user = None,
        subscriptionTier = None,
        authMethod = None,
        configDir = profileDir.toString,
        rawDetails = Map.empty
      )
    )

  override def executeKick(account: Account, profileDir: Path, prompt: String, model: String): IO[KickResult] =
    IO.pure(KickResult("", error = Some("FakeAgent never kicks")))

  override def discoverUsage(account: Account, profileDir: Path): IO[List[PoolUsage]] = discover

  override protected def browserLogin(cli: Cli): ProcessRunner.Command = cli()

  override protected def loginPrompt(output: String): Option[Prompt] = None

  override protected def submitCredentials(
      account: Account,
      profileDir: Path,
      req: AuthSubmitRequest
  ): IO[ApiMessage] =
    IO.pure(ApiMessage("FakeAgent stores no credentials", success = false))

  override protected def signOut(account: Account, profileDir: Path): IO[Unit] = IO.unit

  override def importHostCredentials(account: Account, profileDir: Path): IO[Unit] = IO.unit
}
