import Data.Char
import Data.List

main = do
  program <- readFile $ "input.txt"
  let program' = filter (not . isSpace) program

  -- expected: 11
  let p1 = ['r', 'o', 'y', 'g', 'b', 'v']
  -- expected: 30
  let p2 = ['v', 'b', 'g', 'y', 'o', 'r']
  -- expected: 35
  let p3 = ['v', 'v', 'v', 'v', 'v', 'v']

  let distance = 0
  let distance' = foldl nextDist distance program'
  putStrLn $ "Part 1: " ++ show distance'

nextDist :: Int -> Char -> Int
nextDist distance color =
  -- let colors = ['r', 'o', 'y', 'g', 'b', 'v']
  --    curr_colors = drop (distance `mod` 6) colors
  let colors = cycle ['r', 'o', 'y', 'g', 'b', 'v']
      curr_colors = drop distance colors
   in distance + distUntil color curr_colors

distUntil :: Char -> [Char] -> Int
distUntil color colors =
  let Just distance = findIndex (== color) colors
   in if distance == 0 then 6 else distance
