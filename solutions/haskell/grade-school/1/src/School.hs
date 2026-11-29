module School (School, add, empty, grade, sorted) where

import qualified Data.Map as M
import qualified Data.Set as S

type School = M.Map Int (S.Set String)

add :: Int -> String -> School -> School
add gradeNum = M.insertWith S.union gradeNum . S.singleton

empty :: School
empty = M.empty

grade :: Int -> School -> [String]
grade gradeNum school = maybe [] S.toList (M.lookup gradeNum school)

sorted :: School -> [(Int, [String])]
sorted = map (fmap S.toList) . M.assocs
