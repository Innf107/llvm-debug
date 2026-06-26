module Interpreter (State, step, undo) where

import Syntax

data State = MkState
    { previous :: Maybe State
    , program :: Program
    , currentBlock :: BlockDescriptor
    , currentInstruction :: Int
    }

getCurrentInstruction :: State -> IO Instruction
getCurrentInstruction state = undefined

step :: State -> IO State
step state = do
    undefined

undo :: State -> IO (Maybe State)
undo state = pure state.previous
