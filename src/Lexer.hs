{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE UndecidableInstances #-}

module Lexer where

import Prelude hiding (lex)

import Data.Text (Text)
import Data.Text qualified as Text

import Data.Char qualified as Char
import qualified Text.Megaparsec as Megaparsec
import Data.Foldable (toList)
import Data.List (intercalate)

data Token
    = Global Text
    | Local Text
    | Ident Text
    | IntType {sizeInBits :: Int}
    | Int Int
    | LParen
    | RParen
    | LBrace
    | RBrace
    | Colon
    | Equals
    | Comma
    deriving (Show, Eq, Ord)

newtype TokenStream = MkTokenStream [Token]
    deriving newtype (Megaparsec.Stream)

pattern (:!) :: Char -> Text -> Text
pattern x :! xs <- (Text.uncons -> Just (x, xs))

pattern EOF :: Text
pattern EOF <- (Text.uncons -> Nothing)

{-# COMPLETE (:!), EOF #-}

lex :: Text -> [Token]
lex = \case
    EOF -> []
    '(' :! rest -> LParen : lex rest
    ')' :! rest -> RParen : lex rest
    '{' :! rest -> LBrace : lex rest
    '}' :! rest -> RBrace : lex rest
    ':' :! rest -> Colon : lex rest
    '=' :! rest -> Equals : lex rest
    ',' :! rest -> Comma : lex rest
    '@' :! rest -> lexIdent Global rest
    '%' :! rest -> lexIdent Local rest
    'i' :! rest@(c :! _)
        | c `elem` ("0123456789" :: String) -> lexNumber IntType rest
    '-' :! rest -> lexNumber (\int -> Int (-int)) rest
    text@(c :! rest)
        | Char.isSpace c -> lex rest
        | c `elem` ("0123456789" :: String) -> lexNumber Int text
        | isIdentChar c -> lexIdent Ident text
    text -> error $ "lexical error at: " <> show (Text.take 20 text)

-- TODO: negatives
lexNumber :: (Int -> Token) -> Text -> [Token]
lexNumber makeToken = go 0
  where
    go soFar = \case
        text@(c :! rest)
            | c `elem` ("0123456789" :: String) -> go (soFar * 10 + fromEnum c - fromEnum '0') rest
            | otherwise -> makeToken soFar : lex text
        EOF -> [makeToken soFar]

lexIdent :: (Text -> Token) -> Text -> [Token]
lexIdent makeToken text = do
    let (ident, rest) = Text.span isIdentChar text
    makeToken ident : lex rest

isIdentChar :: Char -> Bool
isIdentChar char = Char.isAlphaNum char || (char `elem` ("_" :: String))