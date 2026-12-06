import System.Environment (getArgs)

main :: IO ()
main = do
    args <- getArgs
    case args of
      [name] -> do
        raw <- readFile name
        print raw
      _ -> putStrLn "need file"
