{-# LANGUAGE LambdaCase #-}

module Dominoes (chain) where

import qualified Data.Map as M
import Data.Bifunctor (Bifunctor(first))
import Data.List (foldl')

type Graph v = M.Map v (M.Map v Int)

chain :: [(Int, Int)] -> Maybe [(Int, Int)]
chain [] = Just []
chain dominoes = do
  u <- getArbitraryVertex g
  (result,restGraph) <- findPath u u g
  if M.null restGraph then Just result else Nothing
  where
    g = fromEdgeList dominoes

findPath :: (Ord v, Show v) => v -> v -> Graph v -> Maybe ([(v,v)], Graph v)
findPath start end g
  | start == end && start `M.notMember` g = Just ([], g)
  | Just (v, g') <- getArbitraryEdgeFrom start g
  , Just (foundPath,restGraph) <- first ((start,v) : ) <$> findPath v end g'
  = if start `M.member` restGraph then
      first (<> foundPath) <$> findPath start start restGraph
    else
      Just (foundPath,restGraph)
  | otherwise = Nothing

getArbitraryVertex :: Ord v => Graph v -> Maybe v
getArbitraryVertex = fmap fst . M.lookupMin

getArbitraryEdgeFrom :: Ord v => v -> Graph v -> Maybe (v, Graph v)
getArbitraryEdgeFrom u graph = do
  x <- M.lookup u graph
  v <- fst <$> M.lookupMin x
  pure (v, deleteEdge (u, v) graph)

addEdge :: Ord v => (v,v) -> Graph v -> Graph v
addEdge (u,v) = M.insertWith (M.unionWith (+)) u (M.singleton v 1)
              . M.insertWith (M.unionWith (+)) v (M.singleton u 1)

deleteEdge :: Ord v => (v,v) -> Graph v -> Graph v
deleteEdge (u,v) = dec u v . dec v u
  where
    dec a b g = let g' = M.adjust (M.update (\case 1 -> Nothing; x -> Just (x-1)) b) a g
                in  case null <$> M.lookup a g' of
                      Just True -> M.delete a g'
                      _         -> g'

fromEdgeList :: Ord v => [(v, v)] -> Graph v
fromEdgeList = foldl' (flip addEdge) M.empty