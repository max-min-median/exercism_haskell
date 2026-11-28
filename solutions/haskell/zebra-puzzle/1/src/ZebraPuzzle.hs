module ZebraPuzzle (Resident(..), Solution(..), solve) where

import qualified Data.Vector as V
import Data.List (intersect, find)
import Data.Maybe (fromMaybe)

data Resident = Englishman | Spaniard | Ukrainian | Norwegian | Japanese deriving (Eq, Show)
data Color = Red | Green | Blue | Ivory | Yellow deriving (Eq, Show)
data Pet = Snail | Dog | Fox | Horse | Zebra deriving (Eq, Show)
data Drink = Coffee | Tea | Milk | Juice | Water deriving (Eq, Show)
data Hobby = Dancing | Painting | Reading | Football | Chess deriving (Eq, Show)

data Solution = Solution { waterDrinker :: Resident
                         , zebraOwner :: Resident
                         } deriving (Eq, Show)

data House = House { getResident :: Maybe Resident
                   , getColor :: Maybe Color
                   , getPet :: Maybe Pet
                   , getDrink :: Maybe Drink
                   , getHobby :: Maybe Hobby
                   } deriving Eq

instance Show House where
  show (House r c p d h) = unwords [showJust r, showJust c, showJust p, showJust d, showJust h]
    where
      showJust (Just x) = show x
      showJust Nothing = "-"

data Slot a = Slot { slotGet :: House -> Maybe a
                   , slotSet :: a -> House -> House }

type Poss = V.Vector House

residentSlot :: Slot Resident
residentSlot = Slot getResident $ \x h -> h { getResident = Just x }

colorSlot :: Slot Color
colorSlot = Slot getColor $ \x h -> h { getColor = Just x }

petSlot :: Slot Pet
petSlot = Slot getPet $ \x h -> h { getPet = Just x }

drinkSlot :: Slot Drink
drinkSlot = Slot getDrink $ \x h -> h { getDrink = Just x }

hobbySlot :: Slot Hobby
hobbySlot = Slot getHobby $ \x h -> h { getHobby = Just x }

slotNum :: Eq a => (Slot a, a) -> Poss -> Either (V.Vector Int) Int
slotNum (slot,x) poss = case V.findIndex (\p -> slotGet slot p == Just x) poss of
  Just n  -> Right n
  Nothing -> Left $ V.findIndices (\p -> slotGet slot p == Nothing) poss

vIntersect :: Eq a => V.Vector a -> V.Vector a -> [a]
vIntersect v1 v2 = intersect (V.toList v1) (V.toList v2)

link :: (Eq a, Eq b) => (Slot a, a) -> (Slot b, b) -> Poss -> [Poss]
link (slotA,a) (slotB,b) p = case (slotNum (slotA,a) p, slotNum (slotB,b) p) of
  (Right x, Right y) -> if x == y then [p] else []
  (Right x, Left ys) -> if x `V.elem` ys then [p V.// [(x, slotSet slotB b (p V.! x))]] else []
  (Left xs, Right y) -> if y `V.elem` xs then [p V.// [(y, slotSet slotA a (p V.! y))]] else []
  (Left xs, Left ys) -> map (\i -> p V.// [(i, slotSet slotA a . slotSet slotB b $ p V.! i)]) (xs `vIntersect` ys)

followedBy :: (Eq a, Eq b) => (Slot a, a) -> (Slot b, b) -> Poss -> [Poss]
followedBy (slotA,a) (slotB,b) p = case (slotNum (slotA,a) p, slotNum (slotB,b) p) of
  (Right x, Right y) -> if x + 1 == y then [p] else []
  (Right x, Left ys) -> if x+1 `V.elem` ys then [p V.// [(x+1, slotSet slotB b (p V.! (x+1)))]] else []
  (Left xs, Right y) -> if y-1 `V.elem` xs then [p V.// [(y-1, slotSet slotA a (p V.! (y-1)))]] else []
  (Left xs, Left ys) -> map (\i -> p V.// [(i, slotSet slotA a (p V.! i)), (i+1, slotSet slotB b (p V.! (i+1)))]) (xs `vIntersect` (V.map (subtract 1) ys))

nextTo :: (Eq a, Eq b) => (Slot a, a) -> (Slot b, b) -> Poss -> [Poss]
nextTo sA sB p = followedBy sA sB p <> followedBy sB sA p

setIndex :: Eq a => Int -> (Slot a, a) -> Poss -> [Poss]
setIndex i (slotA,a) p = case slotNum (slotA,a) p of
  Right x -> if x == i then [p] else []
  Left xs -> if i `V.elem` xs then [p V.// [(i, slotSet slotA a (p V.! i))]] else []

emptyHouse :: House
emptyHouse = House Nothing Nothing Nothing Nothing Nothing

emptyPoss :: Poss
emptyPoss = V.replicate 5 emptyHouse

type Rule = Poss -> [Poss]

rules :: [Rule]
rules = [ link (residentSlot, Englishman) (colorSlot, Red)
        , link (residentSlot, Spaniard) (petSlot, Dog)
        , link (colorSlot, Green) (drinkSlot, Coffee)
        , link (residentSlot, Ukrainian) (drinkSlot, Tea)
        , (colorSlot, Ivory) `followedBy` (colorSlot, Green)
        , link (petSlot, Snail) (hobbySlot, Dancing)
        , link (colorSlot, Yellow) (hobbySlot, Painting)
        , setIndex 2 (drinkSlot, Milk)
        , setIndex 0 (residentSlot, Norwegian)
        , (hobbySlot, Reading) `nextTo` (petSlot, Fox)
        , (hobbySlot, Painting) `nextTo` (petSlot, Horse)
        , link (hobbySlot, Football) (drinkSlot, Juice)
        , link (residentSlot, Japanese) (hobbySlot, Chess)
        , (residentSlot, Norwegian) `nextTo` (colorSlot, Blue)
        ]

applyRules :: [Rule] -> [Poss] -> [Poss]
applyRules [] xs = xs
applyRules (r:rs) xs = applyRules rs (concatMap r xs)

solve :: Solution
solve = case applyRules rules [emptyPoss] of
  [poss] -> fromMaybe (error "Bad solution!") (Solution <$> getWaterDrinker poss <*> getZebraOwner poss)
  []     -> error "No solution found!"
  _      -> error "More than 1 solution found!"
  where
    getWaterDrinker poss = find ((== Nothing) . getDrink) poss >>= getResident
    getZebraOwner poss = find ((== Nothing) . getPet) poss >>= getResident
