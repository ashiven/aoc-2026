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

  let distance = foldl nextDist 0 program'
  putStrLn $ "Part 1: " ++ show distance

  -- Part 2:
  -- sort input descending with weights: r: 6, v: 5, b: 4, g: 3, y: 2, o: 1
  -- then calculate distance of the resulting program

  let p1 = "vrvbvg"
  let p2 = "groovyyoyo"
  let p3 = "roygbvroygbvroygbv"

  let weights =
        reverse . sort $
          map
            ( \c -> case c of
                'r' -> 6
                'v' -> 5
                'b' -> 4
                'g' -> 3
                'y' -> 2
                'o' -> 1
            )
            program'

  let program'' =
        map
          ( \c -> case c of
              6 -> 'r'
              5 -> 'v'
              4 -> 'b'
              3 -> 'g'
              2 -> 'y'
              1 -> 'o'
          )
          weights

  let distance = foldl nextDist 0 program''
  putStrLn $ "Part 2: " ++ show distance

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
