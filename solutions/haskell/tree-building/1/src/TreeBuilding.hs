module TreeBuilding (Record(..), Tree, buildTree, node) where

import Data.List (foldl', sort)
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Tree as T
import Control.Monad (guard)
import Control.Monad.State

data Record = Record { recordId :: Int, parentId :: Int } deriving (Eq, Show)

type Tree = T.Tree Int

node :: Int -> [Tree] -> Tree
node = T.Node

buildTree :: [Record] -> Maybe Tree
buildTree lst = do
  (revMap, nodes) <- foldl' step (Just (M.empty, S.empty)) lst
  guard $ 0 `S.member` nodes
  let
    go :: Int -> State (S.Set Int) (Maybe Tree)
    go n = do
      seen <- get
      if n `S.member` seen then pure Nothing
      else do
        modify' (S.insert n)
        let children = maybe [] sort (M.lookup n revMap)
        subforest <- traverse go children
        pure (T.Node n <$> sequence subforest)
  evalState (go 0) S.empty
  where
    len = length lst
    step result (Record id' par) = do
      (mp, seen) <- result
      guard $ id' `S.notMember` seen
      if (id', par) == (0, 0) then
        pure (mp, S.insert id' seen)
      else if id' > par && id' < len then
        pure (M.insertWith (flip (<>)) par [id'] mp, S.insert id' seen)
      else
        Nothing
