import Data.Array
import Data.Char

-- all starting at index 0
-- square of side-length 2 formula: ul: 0 ur: 1 ll: 0 + 1*4 lr: 1 + 1*4
-- square of side-length 4 formula: ul: 0 ur: 3 ll: 0 + 3*4 lr: 3 + 3*4
-- square of side-length x starting at index i: ul: i ur: i + (x-1) ll: i + (x-1)*gridSize lr: i + (x-1) + (x-1)*gridSize

main = do
  content <- readFile "input.txt"
  let gridList = filter (not . isSpace) content
  let grid = listArray (0, length gridList - 1) gridList

  let g1 = "#.#.#.....#.#.#.....#.#.#"
  let g2 = "#########################"

  let squares = calcSquares squaresGrid grid
  putStrLn $ "Part 1: " ++ show squares

  let g1 = "#.#.#.....#...#.....#.#.#"
  let g2 = "..#.......#...#.......#.."

  -- let test = squaresRot 0 5 g2
  -- putStrLn $ "Test: " ++ show test

  let squares = calcSquares squaresRot grid
  putStrLn $ "Part 2: " ++ show squares

-- - Sums up the squares at every index in the grid
calcSquares :: (Int -> Int -> Array Int Char -> Int) -> Array Int Char -> Int
calcSquares squares grid = foldl' (\acc i -> acc + squaresAtIdx squares i grid) 0 [0 .. (length grid) - 1]

-- - Iterates over all possible side lengths x of squares at i starting from 2 -> 3 -> 4 ...
--   until the index of the lower right corner of the square would exceed the length of the input list
-- - Whenever all four corners contain the char '#' the count is incremented by one
squaresAtIdx :: (Int -> Int -> Array Int Char -> Int) -> Int -> Array Int Char -> Int
squaresAtIdx squares i grid =
  let gridSize = floor $ sqrt $ fromIntegral $ (length grid)
      maxVertical = gridSize - (i `div` gridSize)
      maxHorizontal = gridSize - (i `mod` gridSize)
      maxSide = min maxVertical maxHorizontal
      sideLengths = [2 .. maxSide]
   in foldl' (\acc x -> acc + (squares i x grid)) 0 sideLengths

squaresGrid :: Int -> Int -> Array Int Char -> Int
squaresGrid i x grid =
  let gridSize = floor $ sqrt $ fromIntegral $ (length grid)
      ul = i
      ur = i + (x - 1)
      ll = i + (x - 1) * gridSize
      lr = i + (x - 1) + (x - 1) * gridSize
   in fromEnum $ grid ! ul == '#' && grid ! ur == '#' && grid ! ll == '#' && grid ! lr == '#'

squaresRot :: Int -> Int -> Array Int Char -> Int
squaresRot i x grid =
  let gridSize = floor $ sqrt $ fromIntegral $ (length grid)
   in foldl'
        ( \acc r ->
            let ul = i + (r - 1)
                ur = i + (x - 1) + gridSize * (r - 1)
                ll = i + (x - 1) * gridSize - gridSize * (r - 1)
                lr = i + (x - 1) + (x - 1) * gridSize - (r - 1)
             in acc + (fromEnum $ grid ! ul == '#' && grid ! ur == '#' && grid ! ll == '#' && grid ! lr == '#')
        )
        0
        [1 .. x - 1]
