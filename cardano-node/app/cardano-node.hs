{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TemplateHaskell #-}

import qualified Cardano.Configuration as Cfg
import qualified Cardano.Configuration.CliArgs as CliArgs
import qualified Cardano.Configuration.Commands as Cmds
import qualified Cardano.Crypto.Init as Crypto
import           Cardano.Git.Rev (gitRev)
import           Cardano.Node.Configuration.CardanoConfigAdapter
                   (cardanoConfigToNodeConfiguration)
import           Cardano.Node.Configuration.CardanoConfigCompare
                   (compareConfigurations)
import           Cardano.Node.Configuration.CardanoConfigResolve
                   (ConfigurationDialect (..), classifyConfigurationFile,
                   nodeCliPartialConfiguration)
import           Cardano.Node.Configuration.POM (PartialNodeConfiguration (..),
                   defaultPartialNodeConfiguration, makeNodeConfiguration,
                   parseNodeConfigurationFP)
import           Cardano.Node.Handlers.TopLevel
import           Cardano.Node.Parsers (nodeCLIParser)
import           Cardano.Node.Protocol.SoftwareTag (softwareTag)
import           Cardano.Node.Run (runNode)
import           Cardano.Node.Tracing.Documentation (TraceDocumentationCmd (..),
                   parseTraceDocumentationCmd, runTraceDocumentationCmd)
import           Cardano.Node.Types (ConfigYamlFilePath (..))

import           Control.Exception (displayException)
import           Data.Monoid (Last (..))
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import           Data.Version (showVersion)
import           Main.Utf8 (withUtf8)
import           Options.Applicative
import qualified Options.Applicative as Opt
import           System.Exit (exitFailure)
import           System.Info (arch, compilerName, compilerVersion, os)
import           System.IO (hPutStrLn, stderr)
import           System.IO.CodePage (withCP65001)
import           Text.Printf (printf)

import           Paths_cardano_node (version)

main :: IO ()
main = withCP65001 $ withUtf8 $ do
  Crypto.cryptoInit

  toplevelExceptionHandler $ do
    cmd <- Opt.customExecParser p opts

    case cmd of
      RunCmd args -> do
        warnIfSet args pncMaybeMempoolCapacityOverride "mempool-capacity-override" "MempoolCapacityBytesOverride"
        runNode args
      TraceDocumentation tdc -> runTraceDocumentationCmd tdc
      VersionCmd  -> runVersionCommand
      ConfigCmd act -> act

    where
      p = Opt.prefs Opt.showHelpOnEmpty

      warnIfSet :: PartialNodeConfiguration -> (PartialNodeConfiguration -> Last a) -> String -> String -> IO ()
      warnIfSet args f name key =
          maybe
            (pure ())
            (\_ -> hPutStrLn stderr $ "WARNING: Option --" ++ name ++ " was set via CLI flags.\
            \ This CLI flag will be removed in upcoming node releases.\
            \ Please, set this configuration option in the configuration file instead with key " ++ key ++ ".")
        $ getLast
        $ f args

      opts :: Opt.ParserInfo Command
      opts =
        Opt.info (fmap RunCmd nodeCLIParser
                  <|> fmap TraceDocumentation parseTraceDocumentationCmd
                  <|> parseVersionCmd
                  <|> fmap ConfigCmd configSubcommands
                  <**> helper)

          ( Opt.fullDesc <>
            Opt.progDesc "Start node of the Cardano blockchain."
          )


data Command = RunCmd PartialNodeConfiguration
             | TraceDocumentation TraceDocumentationCmd
             | VersionCmd
             | ConfigCmd (IO ())

-- Yes! A --version flag or version command. Either guess is right!
parseVersionCmd :: Parser Command
parseVersionCmd =
      Opt.subparser
        (mconcat
         [ Opt.commandGroup "Miscellaneous commands"
         , Opt.metavar "version"
         , Opt.hidden
         , command'
           "version"
           "Show the cardano-node version"
           (pure VersionCmd)
         ]
        )
  <|> Opt.flag' VersionCmd
        (  Opt.long "version"
        <> Opt.help "Show the cardano-node version"
        <> Opt.hidden
        )

runVersionCommand :: IO ()
runVersionCommand =
    Text.putStrLn $ mconcat
      [ "cardano-node ", renderVersion version
      , " - ", Text.pack os, "-", Text.pack arch
      , " - ", Text.pack compilerName, "-", renderVersion compilerVersion
      , "\ngit rev ", $(gitRev)
      , "\nsoftware tag ", Text.pack (printf "0x%08x - %d" softwareTag softwareTag)
      ]
  where
    renderVersion = Text.pack . showVersion


command' :: String -> String -> Parser a -> Mod CommandFields a
command' c descr p =
  mconcat
    [ command c (info (p <**> helper) $ mconcat [ progDesc descr ])
    , metavar c
    ]

-- cardano-config subcommands --------------------------------------------------

-- | The @config@ verb: @cardano-node config migrate@, @cardano-node config
-- schema@ and @cardano-node config resolve@, spliced from the shared
-- @cardano-config:commands@ sublibrary. @migrate@ and @schema@ are
-- cardano-config's own commands, unchanged; @resolve@ is a node-specific variant
-- (see 'resolveDualCommand') that additionally cross-checks the node's own parser
-- against cardano-config's.
configSubcommands :: Parser (IO ())
configSubcommands =
  Opt.subparser
    (mconcat
      [ Opt.commandGroup "Configuration commands"
      , Opt.metavar "config"
      , command "config"
          ( info
              (configVerbSubcommands <**> helper)
              ( progDesc
                  "Inspect, migrate and resolve a cardano-node configuration file."
              )
          )
      ])

-- | The commands under the @config@ verb.
configVerbSubcommands :: Parser (IO ())
configVerbSubcommands =
  Opt.hsubparser
    ( Cmds.migrateCommand
        <> Cmds.schemaCommand
        <> resolveDualCommand
    )

-- | A node-specific @resolve@: resolve the configuration with cardano-config
-- (printing the result as YAML, exactly like cardano-config's own @resolve@) and,
-- for a legacy configuration, re-resolve it with the node's own POM parser and
-- report any discrepancies between the two. Exits non-zero when they disagree, so
-- it doubles as a CI parity check while the node still has two parsers.
--
-- A cardano-config envelope configuration has nothing to cross-check against:
-- the POM parser cannot read it (which is the whole point of the envelope), so
-- @resolve@ just prints the cardano-config result and says so.
resolveDualCommand :: Mod CommandFields (IO ())
resolveDualCommand =
  command "resolve"
    ( info
        (runDualResolve <$> Cmds.resolveOptionsParser)
        ( progDesc
            ( "Resolve a cardano-node configuration (defaults + file + CLI) and print the "
                <> "result as YAML. A legacy (pre-cardano-config) configuration is resolved "
                <> "with both the node and cardano-config parsers and any discrepancy between "
                <> "them is reported (exit non-zero if they disagree)."
            )
        )
    )

runDualResolve :: Cmds.ResolveOptions -> IO ()
runDualResolve resolveOpts = do
  -- Print the resolved configuration using cardano-config's own renderer (which
  -- honours --with-geneses); this also terminates via 'die' if resolution fails.
  Cmds.runResolveCommand resolveOpts
  classifyConfigurationFile configFp >>= \case
    CardanoConfigDialect ->
      putStrLn $
        "resolve: this is a cardano-config envelope configuration; the node's own parser"
          <> " cannot read it, so there is nothing to cross-check."
    LegacyDialect -> do
      discrepancies <- resolveDiscrepancies cli
      case discrepancies of
        [] ->
          putStrLn "resolve: the node and cardano-config parsers agree on the resolved configuration."
        ds -> do
          hPutStrLn stderr $
            "resolve: " <> show (length ds)
              <> " discrepancy(ies) between the node and cardano-config parsers:"
          mapM_ (hPutStrLn stderr . ("  - " <>)) ds
          exitFailure
 where
  cli = Cmds.resolveCliArgs resolveOpts
  configFp = CliArgs.configFilePath cli

-- | Resolve a legacy configuration file (+ CLI) both ways and return the
-- divergences.
--
-- Both sides are built from the same two inputs, each by its own parser: the
-- configuration file, and the flags this command was given. The node side is
-- assembled exactly as @cardano-node run@ assembles it (node defaults, then the
-- file, then the node's own command-line layer, see
-- 'nodeCliPartialConfiguration'), so what @resolve@ reports is what a node
-- started with these flags reports at startup — the database path and the
-- shutdown configuration included.
resolveDiscrepancies :: Cfg.CliArgs -> IO [String]
resolveDiscrepancies cli = do
  (fileCfg, _warns) <- Cfg.parseConfigurationFiles configFp
  case Cfg.resolveConfiguration cli fileCfg of
    Left err ->
      pure ["cardano-config failed to resolve the configuration: " <> displayException err]
    Right (cfgNc, _) ->
      case cardanoConfigToNodeConfiguration cfgNc of
        Left adaptErr -> pure ["cardano-config configuration could not be adapted: " <> adaptErr]
        Right adaptedNc -> do
          filePartial <- parseNodeConfigurationFP (Just (ConfigYamlFilePath configFp))
          (mCliPartial, cliReport) <- nodeCliPartialConfiguration configFp
          let fileLayer = defaultPartialNodeConfiguration <> filePartial
              pom = maybe fileLayer (fileLayer <>) mCliPartial
          case makeNodeConfiguration pom of
            Left err -> pure (cliReport <> ["node parser (makeNodeConfiguration) failed: " <> err])
            Right pomNc -> pure (cliReport <> compareConfigurations pomNc adaptedNc)
 where
  configFp = CliArgs.configFilePath cli
