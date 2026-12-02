{-# LANGUAGE OverloadedStrings, PatternSynonyms, ViewPatterns #-}

{- sv2v
 - Author: Zachary Snow <zach@zachjs.com>
 -
 - Identifiers
 -
 - Identifiers are stored packed rather than as lists of characters. Large
 - designs mention millions of names, and a `String` costs 24 bytes per
 - character, which dominated both memory usage and time spent in garbage
 - collection and in comparisons within ordered maps.
 -}

module Language.SystemVerilog.AST.Identifier
    ( Identifier
    , pattern EmptyId
    , packId
    , unpackId
    , nullId
    , lengthId
    , mapId
    , isPrefixOfId
    , isSuffixOfId
    , isInfixOfId
    ) where

import Data.String (IsString(..))
import qualified Data.Text as T
import Text.Printf (PrintfArg(..))

newtype Identifier = Identifier T.Text
    deriving (Eq, Ord)

-- identifiers are shown just like the strings they represent
instance Show Identifier where
    showsPrec p = showsPrec p . unpackId

instance IsString Identifier where
    fromString = packId

instance Semigroup Identifier where
    Identifier a <> Identifier b = Identifier (a <> b)

instance Monoid Identifier where
    mempty = Identifier T.empty

instance PrintfArg Identifier where
    formatArg = formatArg . unpackId

packId :: String -> Identifier
packId = Identifier . T.pack

unpackId :: Identifier -> String
unpackId (Identifier t) = T.unpack t

-- the empty identifier, usable in patterns and expressions
pattern EmptyId :: Identifier
pattern EmptyId <- (nullId -> True) where
    EmptyId = Identifier T.empty

nullId :: Identifier -> Bool
nullId (Identifier t) = T.null t

lengthId :: Identifier -> Int
lengthId (Identifier t) = T.length t

-- applies a string function to an identifier
mapId :: (String -> String) -> Identifier -> Identifier
mapId f = packId . f . unpackId

isPrefixOfId :: Identifier -> Identifier -> Bool
isPrefixOfId (Identifier a) (Identifier b) = T.isPrefixOf a b

isSuffixOfId :: Identifier -> Identifier -> Bool
isSuffixOfId (Identifier a) (Identifier b) = T.isSuffixOf a b

isInfixOfId :: Identifier -> Identifier -> Bool
isInfixOfId (Identifier a) (Identifier b) = T.isInfixOf a b
