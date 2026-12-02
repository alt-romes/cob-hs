{-# LANGUAGE BlockArguments, DeriveAnyClass, LambdaCase, OverloadedStrings #-}
module Main where

import Control.Exception
import Control.Monad
import Control.Monad.Reader (liftIO, runReaderT)
import Data.Act
import Data.Aeson (FromJSON, Value, eitherDecodeFileStrict', object, (.=))
import Data.Aeson.Text (encodeToLazyText)
import Data.Char (toLower)
import Data.Group
import Data.IORef
import Data.List (isPrefixOf, nub, sortOn)
import qualified Data.Map as M
import qualified Data.Text as T
import GHC.Generics (Generic)
import Lens.Micro ((^..))
import Options.Applicative
import Prettyprinter (defaultLayoutOptions, hardline, layoutPretty, pretty, unAnnotate)
import Prettyprinter.Render.Terminal (renderStrict)
import qualified ShellWords
import System.Console.Haskeline
import System.Directory
import System.Exit
import System.FilePath
import System.IO
import System.IO.Error (ioeGetErrorString)

import Cob.Session
import Cob.RecordM (getDefinition, updDefinition)
import Cob.RecordM.Definition
import Cob.RecordM.Definition.Pretty
import Cobsh.Change
import Cobsh.Parser

data Config = Config { host :: Maybe String, token :: String }
  deriving (Generic, FromJSON)

main :: IO ()
main = do
  (cfg, server, line) <- customExecParser (prefs disambiguate) $ info ((,,)
      <$> optional (strOption (short 'c' <> metavar "FILE" <> help "Configuration with the host and token (default: ~/.config/cobsh/config.json)"))
      <*> optional (strOption (short 's' <> metavar "HOST" <> help "The server, instead of the host in the configuration"))
      <*> lineP mempty <**> helper)
    (progDesc "Edit RecordM definitions; without a command, start a shell")
  Config{host, token} <- either fail pure =<< eitherDecodeFileStrict' =<< maybe (getXdgDirectory XdgConfig ("cobsh" </> "config.json")) pure cfg
  server' <- maybe (fail "No server: use -s HOST or set the host in the configuration") pure (server <|> host)
  color <- hIsTerminalDevice stdout
  active <- newIORef Nothing
  history <- newIORef []
  withSession server' token \s -> do
    let
      cob m = runReaderT m s{verbosity = WARN}
      current = maybe (fail "No active definition: use `-d ID` first") pure =<< readIORef active

      fieldNames = mkCompleter \w -> handle (\(_ :: SomeException) -> pure []) $
        nub . filter (isPrefixOf (map toLower w) . map toLower) . map (T.unpack . fieldName) . (^.. allFields) <$> (cob . getDefinition =<< current)

      runCmd = \case
        Info -> prettyDefinition <$> (cob . getDefinition =<< current)
        Json -> pretty . encodeToLazyText . fieldsJson <$> (cob . getDefinition =<< current)
        ShowField r -> (cob . getDefinition =<< current) >>= \d -> either fail (pure . prettyField d) (onlyField r d)
        Edits es -> do
          i <- current
          d <- cob (getDefinition i)
          let resolve = traverse (\r -> fieldId <$> onlyField r d)
          c@(Change ces) <- either fail pure (change d <$> traverse resolve es)
          let deleted = M.fromList [(fieldId f, f) | (Remove _, Put _ f) <- ces]
          ok <- if null deleted then pure True else do
            putStr (show (fieldsTable (d & fields .~ deleted) <> hardline <> "Delete these fields? (yes/no) ")) >> hFlush stdout
            (`elem` ["y", "yes"]) <$> getLine
          if null ces then pure "Nothing to change" else if not ok then pure "Aborted" else do
            d' <- cob (updDefinition i (c •))
            modifyIORef history ((i, c) :)
            pure (prettyDefinition d')
        Undo -> readIORef history >>= \case
          [] -> fail "Nothing to undo"
          (i, c@(Change ces)) : earlier -> do
            let recreated = [fieldName f | (Remove _, Put _ f) <- ces]
            unless (null recreated) $ putStrLn $ "Warning: recreating " ++ T.unpack (T.intercalate ", " recreated)
              ++ " from the old specification as new fields with new ids, since RecordM can't restore deleted fields"
            writeIORef history earlier
            prettyDefinition <$> cob (updDefinition i (invert c •))

      run (i, c) = do
        forM_ i (writeIORef active . Just . DefId)
        forM_ (c <|> Info <$ i) \cmd -> putStrLn . T.unpack . renderStrict . layoutPretty defaultLayoutOptions . (if color then id else unAnnotate) =<< runCmd cmd

      report e = hPutStrLn stderr (maybe (displayException e) ioeGetErrorString (fromException e))

      shell = handleInterrupt shell $ withInterrupt $ getInputLine "cobsh> " >>= mapM_ \l -> unless (l `elem` ["quit", "exit"]) do
        liftIO $ handle report case parse mempty . (\ws -> if ws == ["help"] then ["--help"] else ws) <$> ShellWords.parse l of
          Left e -> fail e
          Right (Success x) -> run x
          Right (Failure f) -> putStrLn (fst (renderFailure f "cobsh"))
          Right (CompletionInvoked _) -> pure ()
        shell

    case line of
      (Nothing, Nothing) -> runInputT (setComplete (completion fieldNames) defaultSettings) shell
      _ -> run line `catch` \e -> report e >> exitFailure

parse :: Completer -> [String] -> ParserResult (Maybe Int, Maybe Cmd)
parse fieldC = execParserPure (prefs disambiguate) (info (lineP fieldC <**> helper) mempty)

-- | Words are separated by unescaped blanks, as in the shell
completion :: Completer -> CompletionFunc IO
completion fieldC = completeWordWithPrev (Just '\\') " \t" \prev w -> do
  let ws = "cobsh" : either (const (words (reverse prev))) id (ShellWords.parse (reverse prev)) ++ [either (const w) concat (ShellWords.parse w)]
  case parse fieldC (["--bash-completion-index", show (length ws - 1)] ++ concatMap (\x -> ["--bash-completion-word", x]) ws) of
    CompletionInvoked c -> map simpleCompletion . lines <$> execCompletion c "cobsh"
    _ -> pure []

--------------------------------------------------------------------------------

fieldsJson :: HasFields s => s -> [Value]
fieldsJson s =
  [ object
    [ "id" .= idText (fieldId f), "name" .= fieldName f, "mandatory" .= (f ^. spec . isMandatory)
    , "duplicable" .= (f ^. spec . isDuplicable), "description" .= descText (f ^. spec . description)
    , "condition" .= fmap condText (f ^. spec . condition), "fields" .= fieldsJson f ]
  | f <- sortOn fieldOrder (M.elems (s ^. fields)) ]
