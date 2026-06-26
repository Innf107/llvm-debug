{-# LANGUAGE BlockArguments #-}
module Main (main) where

import Syntax
import Lexer qualified
import Parser qualified

import Data.Text.IO qualified as Text.IO
import Text.Megaparsec (errorBundlePretty, ParseErrorBundle (..), ParseError (..))
import Data.Foldable (for_, toList)
import Data.List (intercalate)


main :: IO ()
main = do
    example <- Text.IO.readFile "fib.ll"
    let tokens = Lexer.lex example
    case Parser.parse "fib.ll" tokens of
        Right syntax -> print syntax
        Left error -> for_ error.bundleErrors \case
            FancyError{} -> undefined
            TrivialError _ Nothing expected -> putStrLn $ "Parse error: expected one of " <> intercalate ", " (map show (toList expected))
            TrivialError _ (Just unexpected) expected -> do
                putStrLn $ "Parse error: unexpected " <> show unexpected <> ". Expected one of " <> intercalate ", " (map show (toList expected))
