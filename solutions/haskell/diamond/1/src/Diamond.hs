module Diamond (diamond) where

import Data.Char (isAlpha, toUpper)

diamond :: Char -> Maybe [String]
diamond ch'
  | not (isAlpha ch') = Nothing
  | ch' == 'A' = Just ["A"]
  | otherwise = Just $ topHalf <> drop 1 (reverse topHalf)
  where
    ch = toUpper ch'
    width = 2 * (fromEnum ch - fromEnum 'A') + 1
    topHalf = let sp x = replicate x ' '
                  n = (width-1) `div` 2
              in  [sp n <> "A" <> sp n]
                  <> [ let n' = (width-2-x) `div` 2 in sp n' <> [c] <> sp x <> [c] <> sp n' 
                     | (c, x) <- zip ['B'..ch] [1,3..] ]