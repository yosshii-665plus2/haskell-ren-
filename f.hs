import Text.Read (readMaybe)

f :: (Maybe Int, String) ->  String
f (Nothing, s) = s
f (Just n, s) = show n ++ s

main :: IO ()
main = do
    getLine >>= \input -> do
        let inputa = words input 
        case head inputa of
            "Int" -> putStrLn $ f (readMaybe (head inputa), concat (tail inputa))
            _ -> putStrLn $ concat inputa