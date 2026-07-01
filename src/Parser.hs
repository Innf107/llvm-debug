{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE NoOverloadedLists #-}

module Parser where

import Prelude hiding (EQ)

import Data.Text (Text)
import Data.Void (Void)
import Lexer (Token (..), TokenStream (..))
import Syntax

import Data.Either (partitionEithers)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.Vector.Strict qualified as Vector
import Text.Megaparsec (MonadParsec (try), choice, empty, many, sepBy, single, (<|>))
import Text.Megaparsec qualified as Megaparsec

type Parser = Megaparsec.Parsec Void TokenStream
type ParseError = Megaparsec.ParseErrorBundle TokenStream Void

parse :: FilePath -> [Token] -> Either ParseError Program
parse filename input = do
    declarations <- Megaparsec.parse (many declarations) filename (MkTokenStream input)
    let (functions, globals) = partitionEithers declarations
    pure
        ( MkProgram
            { functions = HashMap.fromList functions
            , globals = HashMap.fromList globals
            }
        )

declarations :: Parser (Either (Name, Function) (Name, Global))
declarations = (Left <$> function) <|> (Right <$> global)

function :: Parser (Name, Function)
function = do
    _ <- single (Ident "define")
    returnType <- type_
    name <- globalName
    _ <- single LParen
    parameters <-
        Vector.fromList <$> flip sepBy (single Comma) do
            parameterType <- type_
            parameterName <- localName
            pure (parameterName, parameterType)
    _ <- single RParen
    (blocks, initial) <- functionBody
    pure (name, MkFunction{returnType, parameters, blocks, initial})

functionBody :: Parser (HashMap BlockDescriptor Block, BlockDescriptor)
functionBody = do
    _ <- single LBrace
    choice
        [ do
            descriptor <- newBlock
            blocks <- parseBlock mempty [] descriptor
            pure (blocks, descriptor)
        , do
            -- If there is no name for the initial block, we assign it one
            let descriptor = MkBlockDescriptor "__0"
            blocks <- parseBlock mempty [] descriptor
            pure (blocks, descriptor)
        , single RBrace *> pure (mempty, MkBlockDescriptor "__0")
        ]
  where
    newBlock = do
        descriptor <- try $ ident <* single Colon
        pure (MkBlockDescriptor descriptor)

    parseBlock blocks instructionsSoFar descriptor = do
        choice
            [ do
                newDescriptor <- newBlock
                let nextBlocks = HashMap.insert descriptor (MkBlock{instructions = Vector.fromList (reverse instructionsSoFar)}) blocks
                parseBlock nextBlocks [] newDescriptor
            , do
                name <- try localName <* single Equals
                instruction <- instruction
                parseBlock blocks ((name, instruction) : instructionsSoFar) descriptor
            , do
                instruction <- instruction
                parseBlock blocks (("_", instruction) : instructionsSoFar) descriptor
            , do
                _ <- single RBrace
                pure (HashMap.insert descriptor (MkBlock{instructions = Vector.fromList (reverse instructionsSoFar)}) blocks)
            ]

instruction :: Parser Instruction
instruction =
    choice
        [ do
            _ <- single (Ident "icmp")
            condition <- condition
            _ <- type_
            arg1 <- value
            _ <- single Comma
            arg2 <- value
            pure (ICmp condition arg1 arg2)
        , do
            _ <- single (Ident "br")
            _ <- type_
            conditionVar <- value
            _ <- single Comma
            _ <- single (Ident "label")
            target1 <- blockDescriptor
            _ <- single Comma
            _ <- single (Ident "label")
            target2 <- blockDescriptor
            pure (CondBr conditionVar target1 target2)
        , do
            _ <- single (Ident "ret")
            _ <- type_
            argument <- value
            pure (Return argument)
        , do
            _ <- single (Ident "sub")
            overflow <- overflowFlag
            _ <- type_
            arg1 <- value
            _ <- single Comma
            arg2 <- value
            pure (Sub overflow arg1 arg2)
        , do
            _ <- single (Ident "add")
            overflow <- overflowFlag
            _ <- type_
            arg1 <- value
            _ <- single Comma
            arg2 <- value
            pure (Add overflow arg1 arg2)
        , do
            _ <- single (Ident "call")
            returnType <- type_
            function <- value
            _ <- single LParen
            arguments <-
                Vector.fromList <$> flip sepBy (single Comma) do
                    _ <- type_
                    value
            _ <- single RParen
            pure (Call{returnType, function, arguments})
        ]

overflowFlag :: Parser OverflowFlag
overflowFlag =
    choice
        [ single (Ident "nuw")
            *> choice
                [ single (Ident "nsw") *> pure MkOverflowFlag{noUnsignedWrap = True, noSignedWrap = True}
                , pure (MkOverflowFlag{noUnsignedWrap = True, noSignedWrap = False})
                ]
        , single (Ident "nsw") *> pure MkOverflowFlag{noUnsignedWrap = False, noSignedWrap = True}
        , pure (MkOverflowFlag{noUnsignedWrap = False, noSignedWrap = False})
        ]

value :: Parser ValueExpr
value =
    choice
        [ single (Ident "poison") *> pure PoisonLiteral
        , single (Ident "undef") *> pure UndefLiteral
        , IntLiteral <$> int
        , LocalVariable <$> localName
        , GlobalVariable <$> globalName
        ]

condition :: Parser Condition
condition = do
    choice
        [ single (Ident "eq") *> pure EQ
        , single (Ident "ne") *> pure NE
        , single (Ident "ugt") *> pure UGT
        , single (Ident "uge") *> pure UGE
        , single (Ident "ult") *> pure ULT
        , single (Ident "ule") *> pure ULE
        , single (Ident "sgt") *> pure SGT
        , single (Ident "sge") *> pure SGE
        , single (Ident "slt") *> pure SLT
        , single (Ident "sle") *> pure SLE
        ]

type_ :: Parser Type
type_ =
    choice
        [ do
            sizeInBits <- intType
            pure (Syntax.Int{sizeInBits})
        , single (Ident "void") *> pure Syntax.Void
        , single (Ident "ptr") *> pure Syntax.Ptr
        ]

blockDescriptor :: Parser BlockDescriptor
blockDescriptor = MkBlockDescriptor <$> localName

global :: Parser (Name, Global)
global = empty

globalName :: Parser Name
globalName = Megaparsec.token asToken mempty
  where
    asToken = \case
        Global name -> Just name
        _ -> Nothing

localName :: Parser Name
localName = Megaparsec.token asToken mempty
  where
    asToken = \case
        Local name -> Just name
        _ -> Nothing

intType :: Parser Int
intType = Megaparsec.token asToken mempty
  where
    asToken = \case
        IntType{sizeInBits} -> Just sizeInBits
        _ -> Nothing

int :: Parser Int
int = Megaparsec.token asToken mempty
  where
    asToken = \case
        Lexer.Int value -> Just value
        _ -> Nothing

ident :: Parser Text
ident = Megaparsec.token asToken mempty
  where
    asToken = \case
        Ident name -> Just name
        _ -> Nothing
