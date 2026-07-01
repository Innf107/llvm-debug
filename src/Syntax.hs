module Syntax where

import Data.Text (Text)
import Data.Vector.Strict (Vector)

import Data.HashMap.Strict (HashMap)

import Data.Hashable (Hashable)

data Program = MkProgram
    { functions :: HashMap Name Function
    , globals :: HashMap Name Global
    }
    deriving (Show)

data Function = MkFunction
    { returnType :: Type
    , parameters :: Vector (Text, Type)
    , blocks :: HashMap BlockDescriptor Block
    , initial :: BlockDescriptor
    }
    deriving (Show)

data Block = MkBlock
    { instructions :: Vector (Name, Instruction)
    }
    deriving (Show)

newtype BlockDescriptor = MkBlockDescriptor Text
    deriving newtype (Show, Eq, Hashable)

data Instruction
    = ICmp Condition ValueExpr ValueExpr
    | CondBr ValueExpr BlockDescriptor BlockDescriptor
    | Return ValueExpr
    | Sub OverflowFlag ValueExpr ValueExpr
    | Add OverflowFlag ValueExpr ValueExpr
    | Call
        { returnType :: Type
        , function :: ValueExpr
        , arguments :: Vector ValueExpr
        }
    deriving (Show)

data OverflowFlag = MkOverflowFlag
    { noUnsignedWrap :: Bool
    , noSignedWrap :: Bool
    }
    deriving (Show)

data Condition
    = EQ
    | NE
    | UGT
    | UGE
    | ULT
    | ULE
    | SGT
    | SGE
    | SLT
    | SLE
    deriving (Show)

data ValueExpr
    = IntLiteral {value :: Int}
    | PoisonLiteral
    | UndefLiteral
    | LocalVariable Name
    | GlobalVariable Name
    deriving (Show)

data Global = MkGlobal {} deriving (Show)

type Name = Text

data Type
    = Int {sizeInBits :: Int}
    | Ptr
    | Void
    deriving (Show)
