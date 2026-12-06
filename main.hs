import Inside
import Data.Char (toLower)

main :: IO ()
main = do 
    putStrLn "Write verify then an equation to verify an algebraic identity. Write simplify then an expression to simplify the equation"
    loop
    
loop :: IO ()
loop = do
    input <- getLine
    secondloop input

{-     done <- isEOF
    if done
        then return ()
        else do
            input <- getLine
            secondloop input
            
-}

secondloop :: String -> IO ()
secondloop input
    | map toLower (take 6 input) == "verity" = do
        putStrLn ("The capital of france is paris")
        loop
    | map toLower (take 6 input) == "verify" = do 
        putStrLn (results (equal (drop 6 input)))
        loop
    | map toLower (take 8 input) == "simplify" = do
        putStrLn (simplify (drop 8 input))
        loop
    | otherwise = do
        putStrLn ("Error: Command not recognized")
        loop