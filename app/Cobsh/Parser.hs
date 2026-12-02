{-# LANGUAGE BlockArguments, OverloadedStrings #-}
module Cobsh.Parser (Cmd(..), lineP) where

import Data.Text (Text)
import qualified Data.Text as T
import Options.Applicative

import Cob.RecordM.Definition
import Cobsh.Change

data Cmd = Info | Json | ShowField Text | Edits [Edit Text] | Undo | Begin | Commit | Abort

-- | With this completer for the names of fields
lineP :: Completer -> Parser (Maybe Int, Maybe Cmd)
lineP fieldC = (,) <$> optional (option auto (short 'd' <> metavar "ID" <> help "Switch to definition ID")) <*> optional (hsubparser (mconcat
  [ cmd "info" "Show the definition and its fields" (pure Info)
  , cmd "json" "Print the fields as JSON, each with its subfields" (pure Json)
  , cmd "field" "Show or modify a field" ((\r ms -> if null ms then ShowField r else Edits (map (Modify r) ms)) <$> fieldArg <*> many modP)
  , cmd "new" "Add a field, last at the top unless placed"
      ((\n ms p -> Edits [Put p (foldl' (flip applyMod) (simpleDefinition "" "" ^. field n) ms)]) <$> strArgument (metavar "NAME") <*> many modP <*> placeP fieldC)
  , cmd "move" "Move a field, last at the top unless placed" ((\r p -> Edits [MoveTo r p]) <$> fieldArg <*> placeP fieldC)
  , cmd "delete" "Delete a field and its subfields" (Edits . pure . Remove <$> fieldArg)
  , cmd "name" "Rename the definition" (Edits . pure . SetName <$> strArgument (metavar "NAME"))
  , cmd "desc" "Set the definition's description" (Edits . pure . SetDesc <$> strArgument (metavar "TEXT"))
  , cmd "undo" "Revert the last change" (pure Undo)
  , cmd "begin" "Start a transaction: its changes are made at once on `commit`" (pure Begin)
  , cmd "commit" "Make the changes of the transaction" (pure Commit)
  , cmd "abort" "Discard the changes of the transaction" (pure Abort)
  ]))
  where
    cmd n d p = command n (info p (progDesc d))
    fieldArg = strArgument (metavar "FIELD" <> help "Field id or name" <> completer fieldC)

modP :: Parser FieldMod
modP = asum
  [ Rename <$> strOption (long "name" <> metavar "NAME" <> help "Rename the field")
  , AddKw <$> option keyword (long "add" <> short 'a' <> metavar "KEYWORD" <> help "Add a keyword, such as $number" <> completeWith keywords)
  , RemoveKw <$> option keyword (long "remove" <> short 'r' <> metavar "KEYWORD" <> help "Remove a keyword" <> completeWith keywords)
  , SetText <$> option (eitherReader (runFieldDescriptionParser . T.pack)) (long "desc" <> metavar "TEXT" <> help "Set the description following the keywords")
  , SetMandatory <$> (flag' True (long "mandatory" <> help "Make the field mandatory") <|> flag' False (long "optional" <> help "Make the field optional"))
  , SetDuplicable <$> (flag' True (long "duplicable" <> help "Make the field duplicable") <|> flag' False (long "single" <> help "Make the field not duplicable"))
  , SetCondition . Just <$> option (maybeReader (parseCondText . T.pack)) (long "if" <> metavar "COND" <> help "Show the field only when COND holds, e.g. =Yes on the parent's value")
  , flag' (SetCondition Nothing) (long "always" <> help "Always show the field")
  ]
  where
    keyword = eitherReader \s -> case runFieldDescriptionParser (T.pack ('$' : dropWhile (== '$') s)) of
      Right (FieldDesc [KwPart k]) -> Right k
      _ -> Left ("Not a keyword: " ++ s)
    keywords = map show [InstanceLabelKw, InstanceDescriptionKw, ReadOnlyKw, NumberKw, DateTimeKw, DateKw, TimeKw, TextKw]

placeP :: Completer -> Parser (Place Text)
placeP fieldC = asum
  [ After <$> strOption (long "after" <> metavar "FIELD" <> help "Put the field right after FIELD" <> completer fieldC)
  , Under <$> strOption (long "under" <> metavar "FIELD" <> help "Put the field first under FIELD" <> completer fieldC)
  , flag' First (long "first" <> help "Put the field first at the top")
  , pure Last
  ]
