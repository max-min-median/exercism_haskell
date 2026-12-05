module VariableLengthQuantity
  ( encodes
  , decodes
  , DecodeError (..)
  )
where

import Data.Word
import Data.Bits
import Data.List (unfoldr)

data DecodeError
  = IncompleteSequence
  | TooManyBits
  deriving (Show, Eq)

encodes :: [Word32] -> [Word8]
encodes = concatMap (go [])
  where
    go [] x   = go [fromIntegral x .&. 0x7F] (x .>>. 7)
    go acc 0  = acc
    go acc x = go ((fromIntegral x .&. 0x7F .|. 0x80) : acc) (x .>>. 7)

decodes :: [Word8] -> Either DecodeError [Word32]
decodes = go (0 :: Integer)
  where
    go _ []         = Right []
    go _ [a]
      | a `testBit` 7 = Left IncompleteSequence
    go acc (a:as)
      | a `testBit` 7 = go (acc .<<. 7 + fromIntegral a .&. 0x7F) as
      | otherwise     = case acc .<<. 7 + fromIntegral a of
        x | x > fromIntegral (maxBound :: Word32) -> Left TooManyBits
          | otherwise                -> (fromIntegral x :) <$> go 0 as