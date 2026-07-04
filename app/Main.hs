{-# LANGUAGE BlockArguments #-}

module Main (main) where

import Lexer qualified
import Parser qualified
import Syntax

import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (MonadState (..), MonadTrans (lift), StateT, evalStateT)
import Data.Foldable (for_, toList)
import Data.List (intercalate)
import Data.List.NonEmpty qualified as NonEmpty
import Data.List.NonEmpty (pattern (:|))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Interpreter (Interpreter)
import Interpreter qualified
import Interpreter qualified as Intepreter
import Interpreter qualified as Interpeter
import System.Console.Haskeline qualified as Haskeline
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Megaparsec (ParseError (..), ParseErrorBundle (..), errorBundlePretty)

data Command
    = Help
    | Step
    | Break {function :: Name, blockDescriptor :: Maybe BlockDescriptor}
    | Continue
    | Undo
    | Backtrace
    | NOP

parseCommand :: Text -> Either Text Command
parseCommand line = case Text.words line of
    [] -> Right NOP
    (command : arguments) -> case command of
        "help" -> Right Help
        "step" -> case arguments of
            [] -> Right Step
            _ -> Left "Invalid arguments. Usage: step"
        "break" -> case arguments of
            [function] -> Right (Break{function, blockDescriptor = Nothing})
            [function, descriptor] -> Right (Break{function, blockDescriptor = Just (MkBlockDescriptor descriptor)})
            _ -> Left "Invalid arguments. Usage: break <function> [block descriptor]"
        "continue" -> case arguments of
            [] -> Right Continue
            _ -> Left "Invalid arguments. Usage: continue"
        "undo" -> case arguments of
            [] -> Right Undo
            _ -> Left "Invalid arguments. Usage: undo"
        "backtrace" -> case arguments of
            [] -> Right Backtrace
            _ -> Left "Invalid arguments. Usage: backtrace"
        command -> Left ("Invalid command '" <> command <> "'")

example :: IO Program
example = do
    example <- Text.IO.readFile "fib.ll"
    let tokens = Lexer.lex example
    case Parser.parse "fib.ll" tokens of
        Right syntax -> pure syntax
        Left error -> do
            for_ error.bundleErrors \case
                FancyError{} -> undefined
                TrivialError _ Nothing expected -> putStrLn $ "Parse error: expected one of " <> intercalate ", " (map show (toList expected))
                TrivialError _ (Just unexpected) expected -> do
                    putStrLn $ "Parse error: unexpected " <> show unexpected <> ". Expected one of " <> intercalate ", " (map show (toList expected))
            exitFailure

runCommand :: Command -> StateT Interpreter.State (Haskeline.InputT IO) ()
runCommand = \case
    Help -> undefined
    Step -> withInterpreter Interpreter.step put
    Break{} -> undefined
    Continue -> undefined
    Undo -> withInterpreter Interpreter.undo \case
        Nothing -> lift $ Haskeline.outputStrLn "No changes to undo."
        Just state -> put state
    Backtrace -> withInterpreter Interpreter.backtrace \(current :| rest) -> do
        for_ (reverse rest) \name -> lift $ Haskeline.outputStrLn $ "  " <> Text.unpack name
        lift $ Haskeline.outputStrLn  $ "> " <> Text.unpack current
    NOP -> pure ()
  where
    withInterpreter interpreter cont = do
        state <- get
        liftIO (Interpreter.runInterpreter (interpreter state)) >>= \case
            Left (lastState, error) -> do
                put lastState
                lift $ Haskeline.outputStrLn (renderError error)
            Right result -> cont result

renderError :: Intepreter.Error -> String
renderError = show

main :: IO ()
main = do
    (filename, mainFunction) <-
        getArgs >>= \case
            [filename, mainFunction] -> pure (filename, Text.pack mainFunction)
            [filename] -> pure (filename, "main")
            _ -> do
                putStrLn "Invalid arguments. Usage: llvm-debug <file> [main function]"
                exitFailure
    contents <- Text.IO.readFile filename
    let tokens = Lexer.lex contents
    program <- case Parser.parse "fib.ll" tokens of
        Right syntax -> pure syntax
        Left error -> do
            for_ error.bundleErrors \case
                FancyError{} -> undefined
                TrivialError _ Nothing expected -> putStrLn $ "Parse error: expected one of " <> intercalate ", " (map show (toList expected))
                TrivialError _ (Just unexpected) expected -> do
                    putStrLn $ "Parse error: unexpected " <> show unexpected <> ". Expected one of " <> intercalate ", " (map show (toList expected))
            exitFailure
    let initialState = Interpreter.initialStateForFunction program mainFunction
    Haskeline.runInputT Haskeline.defaultSettings $ flip evalStateT initialState loop
  where
    loop =
        lift (Haskeline.getInputLine "*> ") >>= \case
            Nothing -> pure ()
            Just input -> case parseCommand (Text.pack input) of
                Left errorMessage -> do
                    lift $ Haskeline.outputStrLn (Text.unpack errorMessage)
                    loop
                Right command -> do
                    runCommand command
                    loop
