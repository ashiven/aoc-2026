import Data.Char
import Data.List

main = do
  content <- readFile $ "input.txt"
  let program = filter (not . isSpace) content

  let p1 = "roygbv"
  let p2 = "vbgyor"
  let p3 = "vvvvvv"

  let distance = calcDist program
  putStrLn $ "Part 1: " ++ show distance

  -- Part 2:
  -- - sort input descending with weights: r: 6, v: 5, b: 4, g: 3, y: 2, o: 1
  -- - then calculate distance of the resulting program

  let p1 = "vrvbvg"
  let p2 = "groovyyoyo"
  let p3 = "roygbvroygbvroygbv"

  let distance = calcDist $ sortProg program
  putStrLn $ "Part 2: " ++ show distance

sortProg :: String -> String
sortProg program =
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
            program
      programSorted =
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
   in programSorted

calcDist :: String -> Int
calcDist program =
  foldl nextDist 0 program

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
