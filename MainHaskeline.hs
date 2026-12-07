module MainHaskeline where
import Main (loopHelper)
import System.Console.Haskeline

main :: IO ()
main = runInputT defaultSettings (loop 0 "")

loop :: Int -> String -> InputT IO()
loop 0 _ = do -- 0 denotes initial state
    outputStrLn "Write verify then an equation to verify an algebraic identity. Write simplify then an expression to simplify the equation"
    minput <- getInputLine ""
    secondloop minput
loop 1 _ = do
    minput <- getInputLine ""
    secondloop minput
loop 2 xs = do
    outputStrLn xs
    minput <- getInputLine ""
    secondloop minput

secondloop :: Maybe String -> InputT IO ()
secondloop minput = case minput of
    Nothing -> loop 1 ""
    Just input -> loop 2 (loopHelper input)

