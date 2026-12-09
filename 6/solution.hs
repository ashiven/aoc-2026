import Control.Monad (foldM)
import Control.Monad.ST
import Data.Array
import Data.Array.ST
import Data.List

main = do
  putStrLn "Hello"

-- calculate distances of all vertices
-- the maximum distance a vertex has to any other vertex is its eccentricity
-- the vertex with the smallest eccentricity is the central vertex

-- using Floyd-Warshall algorithm
calcDists :: [(Int, Int)] -> Array (Int, Int) Int
calcDists edges =
  let vertices = uniqueIds edges
      sizeV = length vertices
      inf = 10 ^ 6
   in runST $ do
        dist <- newArray ((0, 0), (sizeV - 1, sizeV - 1)) inf :: ST s (STArray s (Int, Int) Int)
        dist' <-
          foldM
            ( \acc (u, v) -> do
                writeArray acc (u, v) 1
                return acc
            )
            dist
            edges
        dist'' <-
          foldM
            ( \acc v -> do
                writeArray acc (v, v) 0
                return acc
            )
            dist'
            vertices
        -- TODO: triple loop
        dist''' <- newArray ((0, 0), (sizeV - 1, sizeV - 1)) inf :: ST s (STArray s (Int, Int) Int)
        freeze dist'''

uniqueIds :: [(Int, Int)] -> [Int]
uniqueIds = nub . concatMap (\(u, v) -> [u, v])
