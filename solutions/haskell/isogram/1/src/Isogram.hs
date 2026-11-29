module Isogram (isIsogram) where

import Data.List (nub)
import Data.Char (isAlpha, toLower)

isIsogram :: String -> Bool
isIsogram xs = nub xs' == xs'
  where
    xs' = map toLower . filter isAlpha $ xs