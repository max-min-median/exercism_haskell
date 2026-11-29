{-# LANGUAGE OverloadedStrings #-}

module Forth
  ( ForthError(..)
  , ForthState
  , evalText
  , toList
  , emptyState
  ) where

import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)
import Data.Foldable (asum)
import Control.Monad (foldM)
import Data.Char (isDigit)

data ForthError
     = DivisionByZero
     | StackUnderflow
     | InvalidWord
     | UnknownWord Text
     deriving (Show, Eq)

type Cmd = ForthState -> Either ForthError ForthState
data ForthState = ForthState { forthStack :: [Int], forthCmds :: M.Map Text [Cmd] }

emptyState :: ForthState
emptyState = ForthState [] baseMap

evalText :: Text -> Cmd
evalText = evalTokens . T.words . T.toLower

evalTokens :: [Text] -> Cmd
evalTokens [] st = Right st
evalTokens (x:xs) st | x == ":" = newDef def st >>= evalTokens (drop 1 rest)
                     | otherwise = parseToken x st >>= foldM (flip ($)) st >>= evalTokens xs
  where
    (def,rest) = span (/= ";") xs

newDef :: [Text] -> ForthState -> Either ForthError ForthState
newDef []     _  = error "newDef: empty definition"
newDef (x:xs) st
  | T.all isDigit x = Left InvalidWord
  | otherwise       = traverse (flip parseToken st) xs >>= \cmds -> Right $ st { forthCmds = M.insert x (concat cmds) (forthCmds st) }

parseToken :: Text -> ForthState -> Either ForthError [Cmd]
parseToken t st = maybe (Left (UnknownWord t)) Right $
  asum [ (\x -> [put x]) <$> (readMaybe (T.unpack t) :: Maybe Int)
       , M.lookup t (forthCmds st) ]

get :: ForthState -> Either ForthError (Int,ForthState)
get st = case forthStack st of
  (x:xs) -> Right $ (x, st { forthStack = xs })
  _      -> Left StackUnderflow

put :: Int -> Cmd
put x st = pure $ st { forthStack = x : forthStack st }

operateWith :: (Int -> Int -> Int) -> Cmd
operateWith op st = get st >>= \(x,st') -> get st' >>= \(y,st'') -> put (op y x) st''

dup, swap, drop', over, add, sub, mul, div' :: Cmd
dup st = get st >>= \(x,_) -> put x st
swap st = get st >>= \(x,st') -> get st' >>= \(y,st'') -> put x st'' >>= put y
drop' st = get st >>= \(_,st') -> pure st'
over st = get st >>= \(_,st') -> get st' >>= \(x,_) -> put x st
add = operateWith (+)
sub = operateWith (-)
mul = operateWith (*)
div' st = get st >>= \(y,st') -> get st' >>= \(x,st'') -> if y == 0 then Left DivisionByZero else put (x `div` y) st''

baseMap :: M.Map Text [Cmd]
baseMap = M.fromList [ ("dup", [dup])
                     , ("swap", [swap])
                     , ("drop", [drop'])
                     , ("over", [over])
                     , ("+", [add])
                     , ("-", [sub])
                     , ("*", [mul])
                     , ("/", [div']) ]

toList :: ForthState -> [Int]
toList = reverse . forthStack