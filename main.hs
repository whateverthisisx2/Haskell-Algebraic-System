module Main where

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
secondloop input = do
    putStrLn (loopHelper input)
    loop

loopHelper :: String -> String
loopHelper input
    | map toLower (take 6 input) == "verity" = "The capital of france is paris"
    | map toLower (take 6 input) == "verify" = fullComp (drop 6 input)
    | map toLower (take 8 input) == "simplify" = (showSimplify (simplify (drop 8 input)) (drop 8 input))
    | otherwise = "Error: Command not recognized"