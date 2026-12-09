import Data.Char
import Data.Set qualified as Set
import Data.Text qualified as T
import Numeric

main = do
  content <- readFile "input.txt"
  -- putStrLn $ show $ words content

  let funcs = map symbolToFunc (words content)

  -- let a = (symbolToFunc "[2]") 123
  -- let a = (symbolToFunc "[*2]") 123
  -- let a = (symbolToFunc "[/2]") 123
  -- let a = (symbolToFunc "[oct]") 123
  -- let a = (symbolToFunc "[bksp]") 123
  -- let a = (symbolToFunc "[1->9]") 123
  -- putStrLn $ show a

  -- triply nested loop over funcs and accumulate all possible compositions in a list
  -- then iterate over the collected compositions and apply them to 0 and collect their results in a set
  -- finally compute the sum of the set

  let comps = []
  let comps' = foldl' (\accOuter f -> foldl' (\accInner g -> accInner ++ [f . g]) accOuter funcs) comps funcs
  let comps'' = foldl' (\accOuter fg -> foldl' (\accInner h -> accInner ++ [fg . h]) accOuter funcs) comps comps'
  let res = sum $ Set.fromList $ map (\f -> f 0) comps''
  putStrLn $ "Part 1: " ++ show res

symbolToFunc :: String -> (Int -> Int)
symbolToFunc ['[', n, ']']
  | isDigit n = (\x -> x * 10 + digitToInt n)
symbolToFunc ['[', '*', n, ']']
  | isDigit n = (\x -> x * digitToInt n)
symbolToFunc ['[', '/', n, ']']
  | isDigit n = (\x -> x `div` digitToInt n)
symbolToFunc ['[', a, '-', '>', b, ']']
  | isDigit a && isDigit b = (\x -> read $ T.unpack $ T.replace (T.singleton a) (T.singleton b) (T.pack $ show x))
symbolToFunc ['[', 'o', 'c', 't', ']'] = (\x -> read $ showOct x "")
symbolToFunc ['[', 'b', 'k', 's', 'p', ']'] = (\x -> if x < 10 then 0 else read $ reverse $ drop 1 $ reverse $ show x)

-- TODO: memoization/visited , consider non-terminating paths, complexity of recursion etc.
applyFuncs :: Int -> Int -> [Int -> Int] -> Int
applyFuncs prev curr funcs =
  if curr `div` 10000 >= 1
    then prev
    else foldl' (\acc f -> acc + applyFuncs curr (f curr) funcs) 0 funcs
