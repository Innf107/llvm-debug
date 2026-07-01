module Value where

import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)

data Value
    = Undef
    | Poison
    | Int {-# UNPACK #-} IntValue

-- TODO: Allow representing poison/undef bits
data IntValue
    = MkIntValue
    { -- INVARIANT: unsignedValue < 2^sizeInBits
      unsignedValue :: Natural
    , sizeInBits :: Int
    }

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
