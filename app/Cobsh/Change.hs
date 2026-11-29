{-# LANGUAGE LambdaCase #-}
module Cobsh.Change
  ( Edit(..), Place(..), FieldMod(..), FieldRef(..)

  , Change(..), change, applyMod

  -- * Utils
  , onlyField
  ) where

import Data.Act
import Data.Char (isSpace)
import Data.Group
import Data.List (sortOn)
import qualified Data.Map as M
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import Lens.Micro ((^..), (^?), to)
import Text.Read (readMaybe)

import Cob.RecordM.Definition
import Cob.RecordM.Definition.Pretty (idText)

--------------------------------------------------------------------------------
-- Edits
--------------------------------------------------------------------------------

data Edit r = SetName Text
            | SetDesc Text
            | Modify r FieldMod
            | Put (Place r) Field
            | Remove r
            | MoveTo r (Place r)
  deriving (Functor, Foldable, Traversable)

data Place r = After r | Under r | First | Last
  deriving (Functor, Foldable, Traversable)

data FieldMod = Rename Text
              | AddKw Keyword
              | RemoveKw Keyword
              | SetText FieldDescription
              | SetMandatory Bool
              | SetDuplicable Bool
              | SetDescription FieldDescription
              | SetCondition (Maybe Condition)

-- | A field by its id, or the only field with this name added after this id
data FieldRef = Id FieldName | Added Text Int

apply :: Edit FieldName -> Definition -> Definition
apply = \case
  SetName n -> \d -> d{defName = n}
  SetDesc t -> \d -> d{defDescription = t}
  Modify k m -> findById k %~ applyMod m
  Put p f -> \d -> put (orLast d p) (renew f) d
  Remove k -> remove k
  MoveTo k p -> \d -> maybe d (\f -> let d' = remove k d in put (orLast d' p) f d') (d ^? findById k)
  where orLast d p = if all (`elem` d ^.. allFields . to fieldId) p then p else Last
        -- RM doesn't accept existing id of a deleted field, so come up with new name.
        renew f = f{fieldId = new (fieldId f), fieldFields = M.fromList [(fieldId sub, sub) | sub <- map renew (M.elems (fieldFields f))]}
          where new = \case ExistingField i -> NewField (T.pack (show i)); k -> k

applyMod :: FieldMod -> Field -> Field
applyMod = \case
  Rename n -> \f -> f{fieldName = n}
  AddKw k -> spec . description %~ (<> FieldDesc [KwPart k])
  RemoveKw k -> spec . description %~ dropKw k
  SetText t -> spec . description %~ \d -> foldMap (FieldDesc . pure . KwPart) (knownKws d) <> t
  SetMandatory b -> spec . isMandatory .~ b
  SetDuplicable b -> spec . isDuplicable .~ b
  SetDescription d -> spec . description .~ d
  SetCondition c -> spec . condition .~ c
  where
    dropKw k (FieldDesc ps) = FieldDesc $ case break (== KwPart k) (reverse ps) of
      (after, _ : before) -> reverse before ++ dropWhile blank (reverse after)
      _ -> ps
      where
        blank = \case RawPart t -> T.all isSpace t; KwPart _ -> False

undo :: Definition -> Edit FieldName -> Edit FieldRef
undo d e = case e of
  SetName _ -> SetName (defName d)
  SetDesc _ -> SetDesc (defDescription d)
  Modify k m -> Id <$> maybe e (Modify k . (`undoMod` m)) (d ^? findById k)
  Put _ f -> Remove (Added (fieldName f) (maximum (0 : [i | ExistingField i <- d ^.. allFields . to fieldId])))
  Remove k -> Id <$> maybe e (Put (placeOf k)) (d ^? findById k)
  MoveTo k _ -> Id <$> MoveTo k (placeOf k)
  where
    undoMod f = \case
      Rename _ -> Rename (fieldName f)
      SetMandatory _ -> SetMandatory (f ^. spec . isMandatory)
      SetDuplicable _ -> SetDuplicable (f ^. spec . isDuplicable)
      AddKw k -> RemoveKw k
      RemoveKw _ -> oldDesc
      SetText _ -> oldDesc
      SetDescription _ -> oldDesc
      SetCondition _ -> SetCondition (f ^. spec . condition)
      where oldDesc = SetDescription (f ^. spec . description)

    placeOf k = case reverse (takeWhile ((/= k) . fieldId) (sortOn fieldOrder (d ^.. siblingsOf k . traverse))) of
      previous : _ -> After (fieldId previous)
      [] -> maybe First Under (listToMaybe [fieldId p | p <- d ^.. allFields, M.member k (fieldFields p)])

put :: Place FieldName -> Field -> Definition -> Definition
put pl f d = case pl of
  After s -> d & siblingsOf s %~ \fs -> insert (1 + length (takeWhile ((/= s) . fieldId) (sorted fs))) fs
  Under p -> d & findById p . fields %~ insert 0
  First -> d & fields %~ insert 0
  Last -> d & fields %~ \fs -> insert (M.size fs) fs
  where
    sorted = sortOn fieldOrder . M.elems
    insert n fs = let (before, after) = splitAt n (sorted fs) in M.fromList [(fieldId sibling, sibling{fieldOrder = o}) | (o, sibling) <- zip [0 ..] (before ++ f : after)]

remove :: FieldName -> Definition -> Definition
remove k = siblingsOf k %~ M.delete k

--------------------------------------------------------------------------------
-- Group action on definitions
--------------------------------------------------------------------------------

newtype Change = Change [(Edit FieldRef, Edit FieldRef)] {- pair (edit, undo) -}

instance Semigroup Change where Change a <> Change b = Change (b ++ a)
instance Monoid    Change where mempty = Change []

instance Group Change where
  invert (Change es) = Change (reverse [(u, e) | (e, u) <- es])

instance Act Change Definition where
  Change es • d = foldl' (\d' (e, _) -> maybe d' (`apply` d') (traverse (resolve d') e)) d es
    where
      resolve ld = \case
        Id k -> Just k
        Added n m -> case [fieldId f | f <- ld ^.. allFields, fieldName f == n, newer (fieldId f)] of
          [k] -> Just k
          _ -> Nothing
          where newer = \case ExistingField i -> i > m; NewField _ -> True

-- | Construct a 'Change' from a list of 'Edit's and the current definition.
change :: Definition -> [Edit FieldName] -> Change
change d es = Change (zip (map (fmap Id) es) (zipWith undo (scanl (flip apply) d es) es))

--------------------------------------------------------------------------------
-- Utils
--------------------------------------------------------------------------------

onlyField :: Text -> Definition -> Either String Field
onlyField r d = case maybe (d ^.. findByName r) (\i -> d ^.. findById (ExistingField i)) (readMaybe (T.unpack r)) of
  [f] -> Right f
  [] -> Left ("No field " ++ show r)
  fs -> Left ("Ambiguous field " ++ show r ++ ", use one of the ids " ++ unwords [idText (fieldId f) | f <- fs])
