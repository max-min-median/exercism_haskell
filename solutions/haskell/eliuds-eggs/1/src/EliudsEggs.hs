module EliudsEggs (eggCount) where

eggCount :: Int -> Int
eggCount 0 = 0
eggCount x = let (q,r) = divMod x 2 in r + eggCount q
