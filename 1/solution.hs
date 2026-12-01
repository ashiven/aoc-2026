import Data.List (sortOn)
import Data.Map (Map, (!))
import Data.Map qualified as Map
import Data.Maybe (isNothing)

main = do
  content <- readFile "input.txt"
  let l = lines content
  let nums = map read l :: [Int]

  let m = Map.empty
  let counts = foldl incCount m nums

  let counts_sorted = sortOn snd $ Map.toList counts

  let counts_highest = map fst $ take 3 $ revList $ counts_sorted
  let res1 = foldl1 (*) counts_highest
  putStrLn $ ("Part 1: " ++ show res1)

  let counts_lowest = map fst $ take 3 $ counts_sorted
  let res2 = foldl1 (*) counts_lowest
  putStrLn $ ("Part 2: " ++ show res2)

incCount :: Map Int Int -> Int -> Map Int Int
incCount counts n = case Map.lookup n counts of
  Nothing -> Map.insert n 1 counts
  (Just c) -> Map.insert n (c + 1) counts

revList :: [a] -> [a]
revList [] = []
revList (x : xs) = revList xs ++ [x]
