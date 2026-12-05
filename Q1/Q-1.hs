import Data.List (sortOn)
import System.Environment (getArgs)

main :: IO ()
main = do
    args <- getArgs
    case args of
      [name] -> do
        raw <- readFile name
        print (getId (reverse (sortOn (\(a,b) -> b) (uniqNums ((map read (words raw)) :: [Int]) [])))) where
          getId ((x,_):(x',_):(x'',_):xs) = x*x'*x''
          getId _ = 0
      _ -> putStrLn "need file"

-- list of numbers -> (uniq number, cardinality) -> second list
uniqNums :: [Int] -> [(Int, Int)] -> [(Int, Int)]
uniqNums [] ul = ul
uniqNums (h:t) ul = case (eExists h ul) of
  True -> uniqNums t (incCard h ul)
  False -> uniqNums t ((h, 1):ul)
  where
    eExists a xs = foldr (\(elem,_) acc -> acc || a == elem) False xs
    incCard x xs = map f xs where
        f (u,c) = case (u == x) of
          True -> (u,(c+1))
          False -> (u,c)
