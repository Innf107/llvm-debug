module Value where

import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import GHC.Stack (HasCallStack)

data Value
    = Undef
    | Poison
    | Int {-# UNPACK #-} IntValue
    deriving (Show)

-- TODO: Allow representing poison/undef bits
data IntValue
    = MkIntValue
    { -- INVARIANT: unsignedValue < 2^sizeInBits
      unsignedValue :: Natural
    , sizeInBits :: Int
    }

instance Show IntValue where
    show value
        | isNegative value = Text.unpack $ showSigned value <> "(" <> showUnsigned value <> ")"
        | otherwise = Text.unpack $ showUnsigned value

showUnsigned :: IntValue -> Text
showUnsigned MkIntValue{unsignedValue, sizeInBits = _} = Text.pack $ show unsignedValue

showSigned :: IntValue -> Text
showSigned MkIntValue{unsignedValue, sizeInBits}
    | unsignedValue < 2 ^ (sizeInBits - 1) = Text.pack $ show unsignedValue
    | otherwise = Text.pack $ "-" <> show (2 ^ sizeInBits - unsignedValue)

negate :: IntValue -> IntValue
negate (MkIntValue{unsignedValue, sizeInBits}) = MkIntValue{unsignedValue = 2 ^ sizeInBits - unsignedValue, sizeInBits}

isNegative :: IntValue -> Bool
isNegative (MkIntValue{unsignedValue, sizeInBits}) = unsignedValue >= 2 ^ (sizeInBits - 1)

isNonNegative :: IntValue -> Bool
isNonNegative value = not (isNegative value)

true :: IntValue
true = MkIntValue{sizeInBits = 1, unsignedValue = 1}

false :: IntValue
false = MkIntValue{sizeInBits = 1, unsignedValue = 0}

instance Eq IntValue where
    intValue1 == intValue2
        | intValue1.sizeInBits /= intValue2.sizeInBits = False
        | otherwise = intValue1.unsignedValue == intValue2.unsignedValue

fromBool :: Bool -> Value
fromBool True = Int true
fromBool False = Int false

unsignedLess :: HasCallStack => IntValue -> IntValue -> Bool
unsignedLess int1 int2
    | int1.sizeInBits /= int2.sizeInBits = error "comparison of int values of different sizes"
    | otherwise = int1.unsignedValue < int2.unsignedValue

signedLess :: HasCallStack => IntValue -> IntValue -> Bool
signedLess int1 int2
    | int1.sizeInBits /= int2.sizeInBits = error "comparison of int values of different sizes"
    | isNegative int1 && isNonNegative int2 = True
    | isNonNegative int1 && isNegative int2 = False
    | otherwise = int1.unsignedValue < int2.unsignedValue