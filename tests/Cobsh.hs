{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Drive the @cobsh@ executable against the sandbox definition
module Main (main) where

import Prelude hiding (id)
import Control.Exception (finally)
import Control.Monad.Reader (runReaderT)
import Data.Aeson (FromJSON, eitherDecode, encodeFile, object, (.=))
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text.Lazy as TL
import Data.Text.Lazy.Encoding (encodeUtf8)
import GHC.Generics (Generic)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

import Test.Tasty hiding (after)
import Test.Tasty.HUnit

import Cob
import Cob.RecordM (getDefinition)
import Cob.RecordM.Definition (Definition(..), DefinitionId(..))

import Sandbox

data Env = Env
  { envTest    :: TestConfig
  , envConfig  :: FilePath
  , envSession :: CobSession
  , envDefId   :: DefinitionId
  }

main :: IO ()
main = do
  path <- configPath
  readConfig path >>= \case
    Left err -> do
      hPutStrLn stderr $ "[cobsh-tests] No usable config at " <> path <> ": " <> err <> ". Skipping."
      defaultMain (testGroup "cobsh (skipped: no config)" [])
    Right cfg -> withSession (host cfg) (token cfg) $ \s -> do
      let env = Env cfg path s{logger = \_ -> pure ()} (DefId (definitionId cfg))
      setupDefinition (envSession env) (envDefId env)
      defaultMain (tests env)

tests :: Env -> TestTree
tests env = dependentTestGroup "cobsh" AllFinish $ map (\(n, t) -> testCase n (restoring env (t env)))
  [ ("json lists the fields with their ids",     testJson)
  , ("field modifies a field",                   testModifyField)
  , ("--if and --always set the condition",      testCondition)
  , ("new places a field",                       testNew)
  , ("move reorders and nests fields",           testMove)
  , ("a repeated name is ambiguous",              testAmbiguousName)
  , ("delete asks first",                        testDelete)
  , ("undo reverts changes in reverse order",    testUndo)
  , ("undo restores a deleted field",            testUndoDelete)
  , ("commit makes a transaction at once",       testCommit)
  , ("commit asks first",                        testCommitDeclined)
  , ("abort discards a transaction",             testAbort)
  , ("a mistake stops the transaction",          testMistake)
  , ("undo in a transaction",                    testUndoInTransaction)
  , ("undo reverts a committed transaction",     testUndoCommit)
  , ("-s overrides the configuration's host",    testServer)
  ]

--------------------------------------------------------------------------------
-- Running cobsh
--------------------------------------------------------------------------------

-- | Run one command on the test definition, answering prompts with the input
cobsh :: Env -> [String] -> String -> IO (ExitCode, String, String)
cobsh env args = readProcessWithExitCode "cobsh" (["-c", envConfig env, "-d", show (envDefId env)] ++ args)

-- | Run one command which must succeed, returning its output
cobsh_ :: Env -> [String] -> IO String
cobsh_ env args = do
  (code, out, err) <- cobsh env args "yes\n"
  assertEqual ("cobsh " ++ unwords args ++ " failed: " ++ err) ExitSuccess code
  pure out

-- | Run these lines in the interactive shell, on the test definition
repl :: Env -> [String] -> IO String
repl env ls = do
  (code, out, err) <- readProcessWithExitCode "cobsh" ["-c", envConfig env]
    (unlines (("-d " ++ show (envDefId env)) : ls))
  assertEqual "cobsh shell failed" ExitSuccess code
  assertBool ("cobsh shell errors: " ++ err) (null err)
  pure out

-- | A field as cobsh lists it, with its subfields
data Row = Row { id :: String, name :: Text, mandatory, duplicable :: Bool, description :: Text, fields :: [Row], condition :: Maybe Text }
  deriving (Eq, Show, Generic)
instance FromJSON Row

listFields :: Env -> IO [Row]
listFields env = either assertFailure pure . eitherDecode . encodeUtf8 . TL.pack =<< cobsh_ env ["json"]

current :: Env -> IO Definition
current env = runReaderT (getDefinition (envDefId env)) (envSession env)

restoring :: Env -> IO a -> IO a
restoring env k = k `finally` setupDefinition (envSession env) (envDefId env)

-- | Run these commands, which must have these resulting fields
fieldsAfter :: Env -> [[String]] -> [(Text, Text, Bool)] -> Assertion
fieldsAfter env cmds expected = do
  mapM_ (cobsh_ env) cmds
  fs <- describeFields <$> current env
  fs @?= expected

contains :: String -> String -> Assertion
contains out s = assertBool (show s ++ " not in:\n" ++ out) (s `isInfixOf` out)

--------------------------------------------------------------------------------
-- Tests
--------------------------------------------------------------------------------

testJson :: Env -> Assertion
testJson env = do
  rs <- listFields env
  [(name r, mandatory r, duplicable r, description r, fields r) | r <- rs] @?=
    [("Email", True, False, "$instanceLabel", []), ("Name", False, False, "", []), ("Kickstarter", False, False, "$[Yes,No]", [])]

testModifyField :: Env -> Assertion
testModifyField env = fieldsAfter env
  [ ["field", "Email", "--remove", "instanceLabel", "--optional"]
  , ["field", "Name", "--add", "number", "--add", "$readonly", "--mandatory", "--desc", "Full name"]
  , ["field", "Kickstarter", "--name", "Backer"]
  ]
  [ ("Email", "", False)
  , ("Name", "$number $readonly Full name", True)
  , ("Backer", "$[Yes,No]", False)
  ]

testCondition :: Env -> Assertion
testCondition env = do
  let nameCondition = (\rs -> condition (rs !! 1)) <$> listFields env
  _ <- cobsh_ env ["field", "Name", "--if", "Kickstarter=Yes"]
  (@?= Just "Kickstarter=Yes") =<< nameCondition
  _ <- repl env ["field Name --always", "undo"]
  (@?= Just "Kickstarter=Yes") =<< nameCondition
  _ <- cobsh_ env ["field", "Name", "--always"]
  (@?= Nothing) =<< nameCondition

testNew :: Env -> Assertion
testNew env = do
  [email, nameField, kickstarter] <- listFields env
  _ <- cobsh_ env ["new", "Notes", "--add", "text", "--under", "Email"]
  after@[Row{fields = [notes]}, _, _] <- listFields env
  after @?= [email{fields = [Row (id notes) "Notes" False False "$text" [] Nothing]}, nameField, kickstarter]

testMove :: Env -> Assertion
testMove env = do
  [email, nameField, kickstarter] <- listFields env
  _ <- cobsh_ env ["move", "Kickstarter", "--under", "Email"]
  _ <- cobsh_ env ["move", "Name", "--first"]
  rs <- listFields env
  rs @?= [nameField, email{fields = [kickstarter]}]

testAmbiguousName :: Env -> Assertion
testAmbiguousName env = do
  _ <- cobsh_ env ["new", "Name", "--under", "Email"]
  [Row{fields = [nested]}, top, _] <- listFields env
  (code, _, err) <- cobsh env ["field", "Name", "--mandatory"] ""
  code @?= ExitFailure 1
  mapM_ (contains err) ["Ambiguous field", id nested, id top]
  _ <- cobsh_ env ["field", id nested, "--mandatory"]
  [Row{fields = [nested']}, top', _] <- listFields env
  (mandatory nested', mandatory top') @?= (True, False)

testDelete :: Env -> Assertion
testDelete env = do
  (_, out, _) <- cobsh env ["delete", "Kickstarter"] "no\n"
  mapM_ (contains out) ["Kickstarter", "Delete these fields?", "Aborted"]
  fieldsAfter env [] sbClientFields
  fieldsAfter env [["delete", "Kickstarter"]] (take 2 sbClientFields)

testUndo :: Env -> Assertion
testUndo env = do
  let state = (,) <$> (defName <$> current env) <*> listFields env
  before <- state
  _ <- repl env
    [ "new Extra --add text --under Email", "field Name --add number", "name Renamed", "move Kickstarter --first"
    , "undo", "undo", "undo", "undo" ]
  after <- state
  after @?= before

testUndoDelete :: Env -> Assertion
testUndoDelete env = do
  out <- repl env ["delete Kickstarter", "yes", "undo"]
  contains out "Warning: recreating Kickstarter"
  fieldsAfter env [] sbClientFields

testServer :: Env -> Assertion
testServer env = do
  tmp <- getTemporaryDirectory
  let cfg = tmp </> "cobsh-test-no-host.json"
      args = ["-c", cfg, "-d", show (envDefId env), "info"]
  encodeFile cfg (object ["token" .= token (envTest env)])
  flip finally (removeFile cfg) $ do
    (code, _, err) <- readProcessWithExitCode "cobsh" args ""
    code @?= ExitFailure 1
    contains err "No server"
    (code', out, err') <- readProcessWithExitCode "cobsh" (["-s", host (envTest env)] ++ args) ""
    assertEqual err' ExitSuccess code'
    contains out "TEST Sandbox Clients"

testCommit :: Env -> Assertion
testCommit env = do
  before <- current env
  [email, nameField, kickstarter] <- listFields env
  out <- repl env ["begin", "new Extra --add text --under Email", "field Extra --mandatory", "move Kickstarter --first", "info", "commit", "yes"]
  contains out "  new Extra --add text --under Email\n  field Extra --mandatory\n  move Kickstarter --first\nCommit these changes?"
  after <- current env
  defVersion after @?= (+ 1) <$> defVersion before
  rs@[_, Row{fields = [extra]}, _] <- listFields env
  rs @?= [kickstarter, email{fields = [Row (id extra) "Extra" True False "$text" [] Nothing]}, nameField]

testAbort :: Env -> Assertion
testAbort env = do
  before <- current env
  out <- repl env ["begin", "new Extra", "delete Kickstarter", "yes", "abort"]
  contains out "Discarded 2 changes"
  after <- current env
  defVersion after @?= defVersion before
  describeFields after @?= sbClientFields

testUndoInTransaction :: Env -> Assertion
testUndoInTransaction env = do
  _ <- repl env ["begin", "new Extra", "name Renamed", "undo", "commit", "yes"]
  d <- current env
  defName d @?= "TEST Sandbox Clients"
  describeFields d @?= sbClientFields ++ [("Extra", "", False)]

testUndoCommit :: Env -> Assertion
testUndoCommit env = do
  let state = (,) <$> (defName <$> current env) <*> listFields env
  before <- state
  _ <- repl env
    [ "begin", "new Extra", "field Extra --mandatory", "new Street --under Extra", "field Name --add number"
    , "name Renamed", "commit", "yes", "undo" ]
  after <- state
  after @?= before

testCommitDeclined :: Env -> Assertion
testCommitDeclined env = do
  before <- current env
  out <- repl env ["begin", "new Extra", "commit", "no", "field Extra --mandatory", "commit", "no", "abort"]
  mapM_ (contains out) ["Not committed", "  new Extra\n  field Extra --mandatory\nCommit these changes?", "Discarded 2 changes"]
  after <- current env
  defVersion after @?= defVersion before

testMistake :: Env -> Assertion
testMistake env = do
  before <- current env
  let script ls = readProcessWithExitCode "cobsh" ["-c", envConfig env] (unlines (("-d " ++ show (envDefId env)) : ls))
  (code, _, err) <- script ["begin", "new Extra", "field Nope --mandatory", "commit", "yes"]
  code @?= ExitFailure 1
  contains err "No field \"Nope\""
  (code', _, err') <- script ["begin", "new Extra", "fiedl Extra --mandatory", "commit", "yes"]
  code' @?= ExitFailure 1
  contains err' "fiedl"
  after <- current env
  defVersion after @?= defVersion before
