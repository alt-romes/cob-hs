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
import Data.Maybe (isJust)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Lens.Micro ((^..))
import Options.Applicative
import Prettyprinter (Doc, (<+>), defaultLayoutOptions, hardline, layoutPretty, pretty, unAnnotate, vsep)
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
import qualified Cobsh.Transaction as Tx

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
  interactive <- hIsTerminalDevice stdin
  active <- newIORef Nothing
  history <- newIORef []
  transaction <- newIORef Nothing
  withSession server' token \s -> do
    let
      cob m = runReaderT m s{verbosity = WARN}
      current = maybe (fail "No active definition: use `-d ID` first") pure =<< readIORef active

      -- either the active definition or the pending transaction over the txn definition
      definition = maybe (cob . getDefinition =<< current) (pure . Tx.definition) =<< readIORef transaction

      commit c = do
        i <- current
        d' <- cob (updDefinition i (c •))
        modifyIORef history ((i, c) :)
        pure (prettyDefinition d')

      transact step = do
        (t, r) <- step =<< readIORef transaction
        r <$ writeIORef transaction t

      continue t = pure (Just t, prettyDefinition (Tx.definition t))
      closed = fmap (Nothing,)
      opened = maybe (fail "Not in a transaction: use `begin` first")

      -- Makes the change of command @l@, or keeps it in the transaction
      save l c = transact \case
        Just t -> continue (Tx.record l c t)
        Nothing -> closed (commit c)

      fieldNames = mkCompleter \w -> handle (\(_ :: SomeException) -> pure []) $
        nub . filter (isPrefixOf (map toLower w) . map toLower) . map (T.unpack . fieldName) . (^.. allFields) <$> definition

      runCmd l = \case
        Info -> prettyDefinition <$> definition
        Json -> pretty . encodeToLazyText . fieldsJson <$> definition
        ShowField r -> definition >>= \d -> either fail (pure . prettyField d) (onlyField r d)
        Edits es -> do
          d <- definition
          let resolve = traverse (\r -> fieldId <$> onlyField r d)
          c@(Change ces) <- either fail pure (change d <$> traverse resolve es)
          let deleted = M.fromList [(fieldId f, f) | (Remove _, Put _ f) <- ces]
          ok <- if null deleted then pure True else confirm (fieldsTable (d & fields .~ deleted) <> hardline <> "Delete these fields?")
          if null ces then pure "Nothing to change" else if not ok then pure "Aborted" else save l c
        Begin -> transact \case
          Just _ -> fail "Already in a transaction: `commit` or `abort` it first"
          Nothing -> (\d -> (Just (Tx.begin d), "Started a transaction: `commit` makes its changes at once")) <$> (cob . getDefinition =<< current)
        Commit -> transact $ opened \t -> case Tx.commands t of
          [] -> closed (pure "Nothing to commit")
          ls -> confirm (vsep [pretty ("  " ++ cl) | cl <- ls] <> hardline <> "Commit these changes?") >>= \case
            False -> pure (Just t, "Not committed: the transaction goes on")
            True -> closed (commit (Tx.change t))
        Abort -> transact $ opened \t -> closed (pure ("Discarded" <+> pretty (length (Tx.commands t)) <+> "changes"))
        Undo -> transact \case
          Just t -> maybe (fail "Nothing to undo in the transaction") continue (Tx.undo t)
          Nothing -> closed $ readIORef history >>= \case
            [] -> fail "Nothing to undo"
            (i, c@(Change ces)) : earlier -> do
              let recreated = [fieldName f | (Remove _, Put _ f) <- ces]
              unless (null recreated) $ putStrLn $ "Warning: recreating " ++ T.unpack (T.intercalate ", " recreated)
                ++ " from the old specification as new fields with new ids, since RecordM can't restore deleted fields"
              writeIORef history earlier
              prettyDefinition <$> cob (updDefinition i (invert c •))

      run l (i, c) = do
        tx <- readIORef transaction
        when (isJust i && isJust tx) $ fail "In a transaction: `commit` or `abort` it before switching definitions"
        forM_ i (writeIORef active . Just . DefId)
        forM_ (c <|> Info <$ i) \cmd -> putStrLn . T.unpack . renderStrict . layoutPretty defaultLayoutOptions . (if color then id else unAnnotate) =<< runCmd l cmd

      report e = hPutStrLn stderr (maybe (displayException e) ioeGetErrorString (fromException e))

      -- Commands not typed at a terminal stop at the first that fails
      failed e = report e >> unless interactive exitFailure

      shell = handleInterrupt shell $ withInterrupt do
        tx <- liftIO (readIORef transaction)
        getInputLine (if isJust tx then "cobsh (transaction)> " else "cobsh> ") >>= \case
          Just l | l `notElem` ["quit", "exit"] -> do
            liftIO $ handle failed case parse mempty . (\ws -> if ws == ["help"] then ["--help"] else ws) <$> ShellWords.parse l of
              Left e -> fail e
              Right (Success x) -> run l x
              Right (Failure f) -> case renderFailure f "cobsh" of
                (h, ExitSuccess) -> putStrLn h
                (e, _) -> fail e
              Right (CompletionInvoked _) -> pure ()
            shell
          _ -> when (isJust tx) (outputStrLn "Discarded the uncommitted transaction")

    case line of
      (Nothing, Nothing) -> runInputT (setComplete (completion fieldNames) defaultSettings) shell
      _ -> run "" line `catch` \e -> report e >> exitFailure

confirm :: Doc ann -> IO Bool
confirm q = do
  putStr (show (q <+> "(yes/no) ")) >> hFlush stdout
  (`elem` ["y", "yes"]) <$> getLine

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
