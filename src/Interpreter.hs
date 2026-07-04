{-# LANGUAGE MultiWayIf #-}

module Interpreter (
    State,
    initialStateForFunction,
    step,
    undo,
    backtrace,
    Error (..),
    Interpreter,
    runInterpreter,
) where

import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.State.Strict (execStateT)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Vector.Strict (Vector)
import Data.Vector.Strict qualified as Vector
import Numeric.Natural (Natural)
import Syntax
import Value (IntValue (..), Value (..), isNegative, isNonNegative, negate)
import Value qualified
import Prelude hiding (Ordering (..))

data Error
    = UnsignedOverflow
    | SignedOverflow
    deriving (Show)

raiseError :: State -> Error -> Interpreter a
raiseError state error = MkInterpreter $ throwError (state, error)

newtype Interpreter a = MkInterpreter (ExceptT (State, Error) IO a)
    deriving newtype (Functor, Applicative, Monad, MonadIO)

runInterpreter :: Interpreter a -> IO (Either (State, Error) a)
runInterpreter (MkInterpreter exceptT) = runExceptT exceptT

data State = MkState
    { previous :: Maybe State
    , program :: Program
    , callStack :: NonEmpty CallFrame
    }
    deriving (Show)

data CallFrame = MkCallFrame
    { currentFunction :: Name
    , currentBlock :: BlockDescriptor
    , currentInstructionIndex :: Int
    , variableMappings :: HashMap Name Value
    }
    deriving (Show)

initialStateForFunction :: Program -> Name -> State
initialStateForFunction program name = do
    let function = functionDefinition program name
    let initialCallFrame =
            MkCallFrame
                { currentFunction = name
                , currentBlock = function.initial
                , currentInstructionIndex = 0
                , variableMappings = HashMap.empty
                }
    MkState
        { previous = Nothing
        , program
        , callStack = initialCallFrame :| []
        }

functionDefinition :: Program -> Name -> Function
functionDefinition program name = case HashMap.lookup name program.functions of
    Nothing -> error $ "Unbound function: " <> show name
    Just function -> function

blockDefinition :: Function -> BlockDescriptor -> Block
blockDefinition function descriptor = case HashMap.lookup descriptor function.blocks of
    Nothing -> error $ "Unbound block " <> show descriptor <> " in function " <> show function
    Just block -> block

currentCallFrame :: State -> Interpreter CallFrame
currentCallFrame state = pure $ NonEmpty.head state.callStack

currentInstruction :: State -> Interpreter (Name, Instruction)
currentInstruction state = do
    callFrame <- currentCallFrame state
    let function = functionDefinition state.program callFrame.currentFunction
    let block = blockDefinition function callFrame.currentBlock
    case block.instructions Vector.!? callFrame.currentInstructionIndex of
        Just instruction -> pure instruction
        Nothing -> error $ "Instruction index " <> show callFrame.currentInstructionIndex <> " out of bounds for block " <> show callFrame.currentBlock <> " in function " <> show callFrame.currentFunction

step :: State -> Interpreter State
step state = do
    (name, instruction) <- currentInstruction state
    state <- execute state name instruction
    callFrame <- currentCallFrame state
    setCurrentInstructionIndex state (callFrame.currentInstructionIndex + 1)

undo :: State -> Interpreter (Maybe State)
undo state = pure state.previous

backtrace :: State -> Interpreter (NonEmpty Name)
backtrace state = pure $ fmap (\frame -> frame.currentFunction) state.callStack

eval :: State -> ValueExpr -> Interpreter Value
eval state = \case
    IntLiteral{} -> undefined
    PoisonLiteral -> pure Poison
    UndefLiteral -> pure Undef
    LocalVariable name -> do
        frame <- currentCallFrame state
        case HashMap.lookup name frame.variableMappings of
            Nothing -> error $ "Unbound local variable: " <> show name
            Just value -> pure value
    GlobalVariable name -> do
        case HashMap.lookup name state.program.globals of
            Nothing -> case HashMap.lookup name state.program.functions of
                Just function -> undefined
                Nothing -> error $ "Unbound global variable: " <> show name
            Just global -> undefined

execute :: State -> Name -> Instruction -> Interpreter State
execute state targetName instruction = case instruction of
    ICmp condition arg1 arg2 -> do
        value1 <- eval state arg1
        value2 <- eval state arg2
        result <- case value1 of
            Poison -> pure Poison
            Undef -> undefined
            Value.Int int1 -> case value2 of
                Poison -> pure Poison
                Undef -> undefined
                Value.Int int2 -> pure $ Value.fromBool $ case condition of
                    EQ -> int1 == int2
                    NE -> int1 /= int2
                    ULT -> Value.unsignedLess int1 int2
                    ULE -> int1 == int2 || Value.unsignedLess int1 int2
                    UGT -> Value.unsignedLess int2 int1
                    UGE -> int1 == int2 || Value.unsignedLess int2 int1
                    SLT -> Value.signedLess int1 int2
                    SLE -> int1 == int2 || Value.signedLess int1 int2
                    SGT -> Value.signedLess int2 int1
                    SGE -> int1 == int2 || Value.signedLess int2 int1
        setVar state targetName result
    CondBr value thenTarget elseTarget -> undefined
    Return result -> undefined
    Sub overflow arg1 arg2 -> do
        value1 <- eval state arg1
        value2 <-
            eval state arg2 >>= \case
                Value.Int intValue -> pure $ Value.Int $ Value.negate intValue
                Poison -> pure Poison
                Undef -> pure Undef
        executeAdd state targetName overflow value1 value2
    Add overflow arg1 arg2 -> do
        value1 <- eval state arg1
        value2 <- eval state arg2
        executeAdd state targetName overflow value1 value2
    Call{} -> undefined

executeAdd :: State -> Name -> OverflowFlag -> Value -> Value -> Interpreter State
executeAdd state targetName overflow value1 value2 = do
    value <- case (value1, value2) of
        (Poison, _) -> pure Poison
        (_, Poison) -> pure Poison
        (Value.Int int1, Value.Int int2)
            | int1.sizeInBits /= int2.sizeInBits -> error "trying to add ints of different sizes"
            | otherwise -> do
                let sizeInBits = int1.sizeInBits
                let naturalResult = int1.unsignedValue + int2.unsignedValue
                result <-
                    if
                        | overflow.noUnsignedWrap && naturalResult >= 2 ^ sizeInBits -> raiseError state UnsignedOverflow
                        | overflow.noSignedWrap
                            && ( Value.isNegative int1 && Value.isNegative int2 && Value.isNonNegative (MkIntValue{unsignedValue = naturalResult, sizeInBits})
                                    || Value.isNonNegative int1 && Value.isNonNegative int2 && Value.isNegative (MkIntValue{unsignedValue = naturalResult, sizeInBits})
                               ) ->
                            raiseError state UnsignedOverflow
                        | otherwise -> pure (naturalResult `mod` (2 ^ sizeInBits))
                pure (Value.Int (MkIntValue{sizeInBits = int1.sizeInBits, unsignedValue = result}))
        _ -> undefined
    setVar state targetName value

setVar :: State -> Name -> Value -> Interpreter State
setVar state name value = do
    let (currentFrame :| rest) = state.callStack
    let newFrame = currentFrame{variableMappings = HashMap.insert name value currentFrame.variableMappings}
    pure $ state{callStack = newFrame :| rest}

setCurrentInstructionIndex :: State -> Int -> Interpreter State
setCurrentInstructionIndex state newIndex = do
    let (currentFrame :| rest) = state.callStack
    let newFrame = currentFrame{currentInstructionIndex = newIndex}
    pure $ state{callStack = newFrame :| rest}
