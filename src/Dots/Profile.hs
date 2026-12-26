{-# LANGUAGE OverloadedStrings #-}

module Dots.Profile
  ( digest
  , lookupProfile
  , hiddenField
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as AK
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

digestMax :: Int
digestMax = 2500

lookupMax :: Int
lookupMax = 1200

hiddenField :: Text -> Bool
hiddenField name
  | lower `elem` ["migrated_at", "source", "created_at", "updated_at"] = True
  | "cvpath" `T.isPrefixOf` lower = True
  | otherwise = "pl" `T.isInfixOf` lower
  where
    lower = T.toLower name

showField :: Text -> Text -> Text
showField lab v = lab <> ": " <> v

pick :: [(Text, Text)] -> Text -> Maybe Text
pick p k = lookup k p

line :: Text -> Text -> Text
line lab v = showField lab v <> "\n"

fromObject :: Value -> Text -> Maybe Text
fromObject (Object o) k = fmap plain (KM.lookup (AK.fromText k) o)
fromObject _ _ = Nothing

plain :: Value -> Text
plain (String s) = s
plain (Number n) = T.pack (show n)
plain (Bool b) = if b then "true" else "false"
plain _ = ""

objOf :: Value -> Maybe (KM.KeyMap Value)
objOf (Object o) = Just o
objOf _ = Nothing

cvValue :: KM.KeyMap Value -> Text -> Maybe Text
cvValue o k = fmap plain (KM.lookup (AK.fromText k) o)

cvArray :: KM.KeyMap Value -> Text -> Maybe [Value]
cvArray o k = do
  v <- KM.lookup (AK.fromText k) o
  case v of
    Array a -> Just (toList' a)
    _ -> Nothing
  where
    toList' = foldr (:) []

digest :: [(Text, Text)] -> Value -> Text
digest p cv = T.take digestMax (plainPart <> cvPart)
  where
    lineFor k lab = maybe "" (line lab) (pick p k)
    plainPart =
      mconcat
        [ lineFor "fullName" "Name"
        , lineFor "email" "Email"
        , lineFor "phoneIl" "Phone"
        , lineFor "locationCity" "City"
        , lineFor "residencyNote" "Work permit"
        , lineFor "linkedin" "LinkedIn"
        , lineFor "github" "GitHub"
        , lineFor "availability" "Notice"
        , lineFor "salaryLineIlsMonth" "Salary"
        , lineFor "tenureNote" "Tenure"
        ]
    cvPart = case objOf cv of
      Nothing -> ""
      Just o ->
        T.concat
          [ maybe "" (line "Title") (cvValue o "title")
          , maybe "" (line "Status") (cvValue o "status")
          , maybe "" (line "Languages") (cvValue o "languages")
          , maybe "" lineGroups (cvArray o "skills")
          , maybe "" (line "Summary") (cvValue o "summary")
          ]
    lineGroups groups = T.concat [line "Skills" gt | g <- groups, Just gt <- [groupText g]]
    groupText g = do
      inner <- objOf g
      label <- cvValue inner "group"
      case cvArray inner "items" of
        Just items | not (null items) -> pure (label <> ": " <> T.intercalate ", " (map plain items))
        _ -> pure label

lookupProfile :: [(Text, Text)] -> Text -> Text -> Text
lookupProfile p cvPlain query = T.take lookupMax (T.concat (map ((<> "\n") . T.strip) matches))
  where
    q = T.toLower query
    qWords = T.words q
    matches =
      mapMaybe match (mapMaybe fieldLine p ++ cvLines)
    fieldLine (k, v)
      | hiddenField k = Nothing
      | otherwise = Just (k <> ": " <> v)
    cvLines = map T.strip (T.lines cvPlain)
    match t
      | any (`T.isInfixOf` low) qWords = Just t
      | otherwise = Nothing
      where
        low = T.toLower t
