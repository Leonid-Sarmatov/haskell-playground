module ListProblemSolutions where

-- import Data.Set
import Data.Map.Strict

import qualified Data.Vector as DV
-- import qualified Data.Set as DS
import qualified Data.Map.Strict as DMS

-- Given a list of integers, find two adjacent elements with the maximum sum.
--
-- Return the index of the first element of the pair and the sum.
-- If there are multiple pairs with the same maximum sum, choose
-- the one that appears earlier. If there are fewer than two elements, return Nothing.
--
-- [3, -2, 5, 4, -1] → Just (2, 9)
-- [-8, -3, -5]      → Just (1, -8)
-- [1, 2, 1]         → Just (0, 3)
-- [7]               → Nothing
-- []                → Nothing
--
bestAdjacent :: [Int] -> Maybe (Int, Int)
bestAdjacent x = go x 0
    where
        go [a, b] index = Just (index, a + b)
        go (a:bs@(b:_)) index = best_cortage (index, a + b) <$> go bs (index + 1)
        go _ _ = Nothing
        best_cortage a b = if snd a >= snd b then a else b


-- bestAdjacentVec :: V.Vector Int -> Maybe (Int, Int)
-- bestAdjacentVec _ = Nothing

-- Given a vector sorted in non-decreasing order and a
-- target value, find the indices of two distinct
-- elements that are both equal to the target value.
--
-- target = 7, xs = [-4, -1, 0, 3, 5, 8] → Just (1, 5)
-- target = 6, xs = [-4, -1, 0, 3, 5, 8] → Nothing
-- target = 4, xs = [2, 2]               → Just (0, 1)
-- target = 4, xs = [2]                  → Nothing
--
findPair :: Int -> [Int] -> Maybe (Int, Int)
findPair _ [] = Nothing
findPair _ [_] = Nothing
findPair target input = go input 0 (length input - 1)
    where
        go xs l r
            | l >= r = Nothing
            | xs !! r + xs !! l == target = Just (l, r)
            | xs !! (r) + xs !! (l) > target = go xs l (r - 1)
            | xs !! (r) + xs !! (l) < target = go xs (l + 1) r
            | otherwise = Nothing


findPairVec :: Int -> DV.Vector Int -> Maybe (Int, Int)
findPairVec target input = go input 0 (length input - 1)
    where
        go vec l r
            | l >= r = Nothing
            | vec DV.! r + vec DV.! l == target = Just (l, r)
            | vec DV.! (r) + vec DV.! (l) > target = go vec l (r - 1)
            | vec DV.! (r) + vec DV.! (l) < target = go vec (l + 1) r
            | otherwise = Nothing


findPairDemoExample :: IO ()
findPairDemoExample =
    print $ findPair 7 [-4, -1, 0, 3, 5, 8]
