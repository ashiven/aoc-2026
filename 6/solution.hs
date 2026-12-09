import Control.Monad (foldM, when)
import Control.Monad.ST
import Data.Array
import Data.Array.ST
import Data.List
import Data.Map qualified as Map

main = do
  putStrLn "Hello"

-- calculate distances of all vertices
-- the maximum distance a vertex has to any other vertex is its eccentricity
-- the vertex with the smallest eccentricity is the central vertex

calcEccentricities :: [(Int, Int)] -> Map.Map Int Int
calcEccentricities edges =
  let vertices = uniqueIds edges
      sizeV = length vertices
      dist = calcDists edges
      inf = 10 ^ 6
   in Map.fromList $ assocs $ runST $ do
        ecc <- newArray (0, sizeV) inf :: ST s (STArray s Int Int)
        ecc' <-
          foldM
            ( \acc v -> do
                let distsOfV = filter (\((a, b), d) -> a == v || b == v) $ assocs dist
                writeArray acc v (maximum (map snd distsOfV))
                return acc
            )
            ecc
            vertices
        freeze ecc'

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
        dist''' <-
          foldM
            ( \acc k ->
                foldM
                  ( \acc' i ->
                      foldM
                        ( \acc'' j -> do
                            dij <- readArray acc'' (i, j)
                            dik <- readArray acc'' (i, k)
                            dkj <- readArray acc'' (k, j)
                            when (dij > dik + dkj) $ writeArray acc'' (i, j) (dik + dkj)
                            return acc''
                        )
                        acc'
                        [0 .. sizeV - 1]
                  )
                  acc
                  [0 .. sizeV - 1]
            )
            dist''
            [0 .. sizeV - 1]
        freeze dist'''

uniqueIds :: [(Int, Int)] -> [Int]
uniqueIds = nub . concatMap (\(u, v) -> [u, v])
