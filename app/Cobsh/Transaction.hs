module Cobsh.Transaction (Transaction, begin, record, undo, change, definition, commands) where

import Data.Act

import Cob.RecordM.Definition (Definition)
import Cobsh.Change (Change)

-- | The starting definition, and the changes since, each with the command
-- making it, most recent first
data Transaction = Transaction Definition [(String, Change)]

begin :: Definition -> Transaction
begin d = Transaction d []

-- | Append to a transaction
record :: String -> Change -> Transaction -> Transaction
record l c (Transaction d cs) = Transaction d ((l, c) : cs)

-- | Undo a command inside a transaction
undo :: Transaction -> Maybe Transaction
undo (Transaction _ []) = Nothing
undo (Transaction d (_ : cs)) = Just (Transaction d cs)

-- | Fold all changes in the transaction into one
change :: Transaction -> Change
change (Transaction _ cs) = foldMap snd cs

-- | View the definition if the transaction were applied as is now to the
-- original definition
definition :: Transaction -> Definition
definition t@(Transaction d _) = change t • d

-- | A description of the commands in this transaction
commands :: Transaction -> [String]
commands (Transaction _ cs) = reverse (map fst cs)
