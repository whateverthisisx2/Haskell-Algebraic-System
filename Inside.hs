module Inside where 

import Data.Char (isDigit, isSpace, toLower)
import Data.List (nub, (\\), sort, sortBy)
import Data.Ord (comparing)
import Data.Ratio
import qualified Data.Set as Set
import Debug.Trace (trace)
import Data.Maybe
import System.IO

data Expr
    = Const Rational
    | Error Int
    | Var String
    | Par Int
    | Add [Expr]
    | Mul [Expr]
    | Div [Expr]
    | Pow [Expr]
    deriving (Show, Eq, Ord)

wordify :: String -> ([Expr] -> Expr)
wordify "+" = Add
wordify "*" = Mul
wordify "/" = Div
wordify "^" = Pow
wordify _ = const (Error 1)

type Tokens = [String]

type Binding = (Int, [Expr] -> Expr)

getVarsOfTokens :: Tokens -> String
getVarsOfTokens xs = (nub (concat (xs))) \\ "0123456789+-*/^()"

isNumber :: String -> Bool
isNumber ('-':xs) = isNumber xs
isNumber xs = not (null xs) && all isDigit xs

tokenize :: String -> Tokens -> Tokens
tokenize "" tks = tks
tokenize str tks
    | elem (head str) "0123456789" = tokenize (drop (length firstint) str) (tks ++ [firstint])
    | otherwise = tokenize (tail str) (tks ++ [[head str]])
    where
        firstint = getint str ""

getint :: String -> String -> String
getint "" progress = progress
getint str progress
    | elem (head str) "0123456789" = getint (tail str) (progress ++ [head str])
    | otherwise = progress

--Function makes x*0 = 0

format :: Tokens -> Tokens -> Tokens
format [] tks2 = tks2
format ("-" : tks1) tks2
    | null tks1 = ["e1"]
    | null tks2 = case tks1 of
        (first : rest)
            | isNumber first && take 1 rest /= ["^"] -> format (("-" ++ first) : rest) []
            | otherwise -> format tks1 ["-1","*"]
        [] -> ["e1"]
    | otherwise = case tks1 of
        (first : rest)
            | last tks2 == "^" && not (null (init tks2)) && elem (last (init tks2)) vars -> ["e2"]
            | isNumber first && take 1 rest /= ["^"] && afterOp ->
                format (("-" ++ first) : rest) tks2
            | isNumber first && take 1 rest /= ["^"] ->
                format (("-" ++ first) : rest) (tks2 ++ ["+"])
            | afterOp ->
                format tks1 (tks2 ++ ["-1","*"])
            | otherwise ->
                format tks1 (tks2 ++ ["+","-1","*"])
        [] -> ["e1"]
    where
        afterOp = last tks2 `elem` ["+","*","/","^","("]
        varstr = getVarsOfTokens (tks1 ++ tks2)
        vars = map (\x -> [x]) varstr

format tks1 tks2
    | length tks1 == 1 = tks2 ++ tks1
    | endsOperand (head tks1) && startsOperand (tks1 !! 1) = format (tail tks1) (tks2 ++ [head tks1] ++ ["*"])
    | otherwise = format (tail tks1) (tks2 ++ [head tks1])
    where
        varstr = getVarsOfTokens (tks1 ++ tks2)
        vars = map (\x -> [x]) varstr
        endsOperand t = isNumber t || t `elem` vars || t == ")"
        startsOperand t = isNumber t || t `elem` vars || t == "("

getparenths :: Tokens -> Tokens -> Int -> Tokens
getparenths tks1 tks2 opened
    | null tks1 = tks2
    | head tks1 == ")" && opened == 1 = tks2   -- stop before the matching ")"
    | head tks1 == "(" = getparenths (tail tks1) (tks2 ++ [head tks1]) (opened + 1)
    | head tks1 == ")" = getparenths (tail tks1) (tks2 ++ [head tks1]) (opened - 1)
    | otherwise = getparenths (tail tks1) (tks2 ++ [head tks1]) opened

addtofirst :: a -> [[a]] -> [[a]]
addtofirst xs [] = [[xs]]
addtofirst xs (first : rest) = (first ++ [xs]) : rest

parenths :: Tokens -> [Tokens] -> Int -> [Tokens]
parenths [] tks2 _ = tks2
parenths ("(":tks1) tks2 n = parenths (drop (length term + 1) tks1) ((addtofirst ("p" ++ show n) tks2) ++ parenths term [] (n + 1)) (n + 1 + nofparenths)
    where
        term = getparenths tks1 [] 1
        nofparenths = length (filter (== "(") term)
parenths tks1 tks2 n = parenths (tail tks1) (addtofirst (head tks1) tks2) n

bindpower :: String -> Int
bindpower xs
    | xs == "+" = 10
    | elem xs ["*","/"] = 20
    | xs == "^" = 30
    | otherwise = 0

bpexpr :: Expr -> Int
bpexpr (Add _)  = 11
bpexpr (Mul _) = 21
bpexpr (Div _) = 21
bpexpr (Pow _) = 30
bpexpr _ = 0

typer :: String -> String
typer xs
    | isNumber xs = "Const"
    | elem xs ["+","-","*","^","/"] = "Operation"
    | length xs == 1 = "Var"
    | filter (=='p') xs /= "" = "Par"
    | otherwise = "Error"

addArg :: Expr -> Expr -> Expr
addArg (Add xs) e = Add (xs ++ [e])
addArg (Mul xs) e = Mul (xs ++ [e])
addArg (Div xs) e = Div (xs ++ [e])
addArg (Pow xs) e = Pow (xs ++ [e])
addArg _ _ = Error 1

simpleparse :: Tokens -> [Expr] -> Expr
simpleparse [] [] = Error 1
simpleparse [] [expr] = expr
simpleparse [] exprs = simpleparse [] ((init (init exprs)) ++ [addArg (last (init exprs)) (last exprs)])
simpleparse tks []
    | typeof == "Const" = simpleparse (tail tks) [Const (fromInteger (read parsand :: Integer))]
    | typeof ==  "Var" = simpleparse (tail tks) [Var parsand]
    | typeof == "Par" = simpleparse (tail tks) [Par (read (tail parsand) :: Int)]
    | otherwise = Error 1
    where
        parsand = head tks
        typeof = typer parsand
simpleparse tks [first]
    | even (length tks) && bindpower (head tks) > 0 = simpleparse (tail tks) [wordify (head tks) [first]]
simpleparse tks exprs
    | odd (length tks) && typeof == "Const" = simpleparse (tail tks) (exprs ++ [Const (fromInteger (read parsand :: Integer))])
    | odd (length tks) && typeof == "Var" = simpleparse (tail tks) (exprs ++ [Var parsand])
    | odd (length tks) && typeof == "Par" = simpleparse (tail tks) (exprs ++ [Par (read (tail parsand) :: Int)])
    | odd (length tks) = Error 1
    | bindpower parsand == 0 = Error 1
    | bindpower parsand > bpexpr addend || (parsand == "^" && bpexpr addend == 30) = simpleparse (tail tks) ((init exprs) ++ [wordify parsand [right]])
    | length exprs > 2 = simpleparse tks ((init (init exprs)) ++ [addArg addend right])
    | otherwise = simpleparse (tail tks) [wordify parsand [addArg addend right]]
    where
        parsand = head tks
        typeof = typer parsand
        addend = last (init exprs)
        right = last exprs

biggestop :: Expr -> ([Expr] -> Expr)
biggestop (Add _) = Add
biggestop (Mul _) = Mul
biggestop (Div _) = Div
biggestop (Pow _) = Pow
biggestop _ = const (Error 1)

isElementary :: Expr -> Bool
isElementary (Const _) = True
isElementary (Var _) = True
isElementary _ = False

isPar :: Expr -> Bool
isPar (Par _) = True
isPar _ = False

extractPar :: Expr -> Int
extractPar (Par x) = x
extractPar _ = -1

children :: Expr -> [Expr]
children (Add xs) = xs
children (Mul xs) = xs
children (Div xs) = xs
children (Pow xs) = xs
children _ = []

st1unravel :: [Expr] -> [Expr] -> [Binding] -> ([Expr],[Binding])
st1unravel [] parsed binds = (parsed, binds)
st1unravel notparsed parsed binds
    | isElementary (parsand) || isPar parsand = st1unravel (tail notparsed) (parsed ++ [parsand]) binds
    | otherwise = st1unravel (tail notparsed) (parsed ++ (children parsand)) (((length parsed),biggestop parsand):binds)
    where
        parsand = head notparsed

st2unravel :: [Expr] -> [Expr] -> [Expr] -> [Expr]
st2unravel _ [] parsed = parsed
st2unravel ref notparsed parsed
    | isPar parsand && extractPar parsand >= 0 &&
        extractPar parsand < length ref =
            st2unravel ref (tail notparsed) (parsed ++ [ref !! extractPar parsand])
    | isPar parsand = st2unravel ref (tail notparsed) (parsed ++ [Error 1])
    | otherwise = st2unravel ref (tail notparsed) (parsed ++ [parsand])
    where
        parsand = head notparsed

unravel :: [Expr] -> [Expr] -> [Binding] -> ([Expr],[Binding])
unravel ref current binds
    | all isElementary current = (current,binds)
    | otherwise =
        let
            (newcurrent, newbinds) = st1unravel current [] []
        in
            unravel ref (st2unravel ref newcurrent []) (newbinds ++ binds)

ravel :: ([Expr],[Binding]) -> Expr
ravel ([],_) = Error 1
ravel ([expression],_) = expression
ravel (expression,[]) = Error 1
ravel (expression,binds)
    | index < 0 || index + 1 >= length expression = Error 1
    | otherwise =
        ravel ((take index expression) ++ [op [expression !! index, expression !! (index + 1)]] ++ (drop (index + 2) expression),tail binds)
    where
        (index,op) = head binds

getCore :: Tokens -> Tokens
getCore input
    | length input < 2 || head input /= "(" = input
    | getparenths (tail input) [] 1 == inside = getCore inside
    | otherwise = input
    where
        inside = init (tail (input))

compparse :: String -> Expr
compparse "" = Error 0
compparse input
    | null tokens = Error 1
    | typer (head tokens) == "Error" = Error (read (tail (head tokens)) :: Int)
    | otherwise =
        let
            equations = map (`simpleparse` []) (parenths tokens [[]] 1)
        in
            ravel (unravel equations [head equations] [])
    where
        rawTokens = format (tokenize (filter (not . isSpace) input) []) []
        tokens = getCore (rawTokens)

isConst :: Expr -> Bool
isConst (Const _) = True
isConst _ = False

extractNo :: Expr -> Rational
extractNo (Const x) = x
extractNo _ = 0

power :: Expr -> [Expr] -> Int -> Expr
power _ _ 0 = Const 1
power base progress 1 = Mul (base : progress)
power base progress pow
    | pow < 0 = Error 3
    | otherwise = power base (base : progress) (pow - 1)

{-

combine :: Expr -> Expr
combine (Mul inside) = flatten inside [] Mul
combine (Mul inside) = flatten inside [] Add
combine (Div [part1, part2])
    | isConst divisor = Mul [part1, Const (1 / extractNo divisor)]
    | otherwise = Error 2
    where
        divisor = combine part2
combine (Pow [part1, part2])
    | isConst pow = power part1 [] pow
    | otherwise = Error 2
    where
        pow = combine part2

flatten :: [Expr] -> [Expr] -> ([Expr] -> Expr) -> Expr
flatten [] parsed operation = operation parsed
flatten toparse parsed operation
    | biggestop parsand == operation = flatten ((children parsand) ++ tail toparse) parsed operation
    | otherwise = flatten (tail toparse) (parsed ++ [parsand]) operation
    where
        parsand = head toparse

helper1 :: Expr -> [Expr]
helper1 (Add inside) = inside
helper1 eq = [eq]

listify :: [Expr] -> [[Expr]]
listify eq = map helper1 eq

distribute :: Expr -> Expr
distribute (Mul inside) = Add (map distribute newinside)
    where
        xs = sequence (listify inside)
        newinside = map Mul xs
distribute (Add inside) = Add (map distribute inside)

calculate :: Expr -> Expr
calculate (Mul inside)
    | rest == [] = Const constants
    | otherwise = Mul ((Const constants) : rest)
    where
        numbers = filter isConst inside
        constants = product (map extractNo numbers)
        rest = filter (not . isConst) inside

-}

helper1 :: Expr -> [Expr]
helper1 (Add inside) = inside
helper1 eq = [eq]

canonize :: Expr -> Expr
canonize (Const no) = Const no
canonize (Var name) = Var name
canonize (Error n) = Error n
canonize (Par n) = Par n
canonize (Mul inside)
    | length something2 == 1 = Mul something
    | otherwise = Add (map canonize (map Mul something2))
    where
        something = concatMap expandMul (map canonize inside)
        something2 = sequence (map helper1 something)
canonize (Add inside) = Add (concat (map helper1 (map canonize inside)))
canonize (Div [part1, part2])
    | isConst divisor && extractNo divisor /= 0 = canonize (Mul [canonize part1, Const (1 / extractNo divisor)])
    | otherwise = Error 2
    where
        divisor = calculate (canonize part2)
canonize (Div _) = Error 1
canonize (Pow [part1, part2])
    | not (containsVar base) && not (containsVar exponent) = calculate (Pow [base, exponent])
    | isConst exponent && denominator (extractNo exponent) == 1 = canonize (power base [] (fromInteger (numerator (extractNo exponent))))
    | otherwise = Error 2
    where
        base = canonize part1
        exponent = calculate (canonize part2)
canonize (Pow _) = Error 1

containsVar :: Expr -> Bool
containsVar (Var _) = True
containsVar (Const _) = False
containsVar (Add inside) = any containsVar inside
containsVar (Mul inside) = any containsVar inside
containsVar (Div inside) = any containsVar inside
containsVar (Pow inside) = any containsVar inside
containsVar _ = False

calculate :: Expr -> Expr
calculate (Const no) = Const no
calculate (Var name) = Var name
calculate (Error n) = Error n
calculate (Par n) = Par n
calculate (Mul inside)
    | all isConst parsed = Const (product (map extractNo parsed))
    | otherwise = Mul parsed
    where
        parsed = map calculate inside
calculate (Add inside)
    | all isConst parsed = Const (sum (map extractNo parsed))
    | otherwise = Add parsed
    where
        parsed = map calculate inside
calculate (Div [part1, part2])
    | isConst left && isConst right && extractNo right /= 0 = Const (extractNo left / extractNo right)
    | isConst right && extractNo right == 0 = Error 3
    | otherwise = Div [left, right]
    where
        left = calculate part1
        right = calculate part2
calculate (Div _) = Error 1
calculate (Pow [part1, part2])
    | isConst left && isConst right && denominator (extractNo right) == 1 && numerator (extractNo right) < 0 && extractNo left == 0 = Error 3
    | isConst left && isConst right && denominator (extractNo right) == 1 = Const (extractNo left ^^ numerator (extractNo right))
    | isConst left && isConst right = Error 3
    | otherwise = Pow [left, right]
    where
        left = calculate part1
        right = calculate part2
calculate (Pow _) = Error 1

data Polynomial
    = Term (Rational, Set.Set (Expr, Int))
    | Sum [Polynomial]
    deriving (Show, Eq, Ord)

getTerm :: Polynomial -> (Rational, Set.Set (Expr, Int))
getTerm (Term something) = something
getTerm _ = (0, Set.empty)

termify :: Expr -> Polynomial
termify (Mul inside) = Term (coeff, helper2 rest)
    where
        coeff = product (map extractNo (filter isConst inside))
        rest = filter (not . isConst) inside
termify (Add inside) = Sum (map termify inside)
termify (Const no) = Term (no, Set.empty)
termify (Var name) = Term (1, Set.singleton (Var name, 1))
termify (Error n) = Term (0, Set.singleton (Error n, 1))
termify (Par n) = Term (1, Set.singleton (Par n, 1))
termify expr = termify (Mul [expr])

helper2 :: [Expr] -> Set.Set (Expr, Int)
helper2 xs = Set.fromList (map (helper3 xs) (nub xs))

helper3 :: [Expr] -> Expr -> (Expr, Int)
helper3 eq term = (term, length (filter (== term) eq))

finalstep :: Polynomial -> Set.Set Polynomial
finalstep (Sum inside)
    | result == [] = Set.fromList [Term (0 % 1, Set.fromList [])]
    | otherwise = Set.fromList result
        where
            terms = nub (map (snd . getTerm) inside)
            result = (mapMaybe (fmap Term . coeffy inside) terms)
        
finalstep term@(Term _)
    | fst (getTerm term) == 0 = Set.fromList [Term (0 % 1, Set.fromList [])]
    | otherwise = Set.singleton term

coeffy :: [Polynomial] -> Set.Set (Expr, Int) -> Maybe (Rational, Set.Set (Expr, Int))
coeffy inside term 
    | coeff == 0 = Nothing
    | otherwise = Just (coeff, term)
        where
            something = filter (\x -> snd x == term) (map getTerm inside)
            coeff = sum (map fst something)

expandMul :: Expr -> [Expr]
expandMul (Mul inside) = inside
expandMul x = [x]

getUntilEqual :: String -> String -> (String, String)
getUntilEqual [] _ = ("+","No Equal Sign")
getUntilEqual ('=' : things) [] = ("+","Invalid syntax") -- "+" represents error
getUntilEqual ('=' : things) parsed = (parsed, things)
getUntilEqual (parsand : things) parsed = getUntilEqual things (parsed ++ [parsand])

addToLastElem :: [[a]] -> a -> [[a]]
addToLastElem xs x = (init xs) ++ (tail xs ++ [[x]])

eqToExprs :: String -> [String] -> [String]
eqToExprs ('=' : things) [] = []
eqToExprs things [] = eqToExprs (tail things) [[head things]]
eqToExprs ('=' : things) parsed 
    | second == '=' = eqToExprs  (things) parsed
    | otherwise = eqToExprs (tail things) (parsed ++ [[second]])
    where
        second = head things
eqToExprs (parsand : things) parsed = eqToExprs things (addToLastElem parsed parsand)
eqToExprs [] parsed = parsed

basicallyEverything :: String -> Set.Set Polynomial
basicallyEverything str = finalstep (termify (canonize (compparse str)))

comp :: (String, String) -> Either String Bool 
comp (e1, e2)
    | leftside == (Error 0) = Left "Error: One side empty"
    | leftside == (Error 1) = Left "Error: Invalid math syntax"
    | elem leftside [(Error 2),(Error 3)] = Left "Error: Not a polynomial"
    | rightside == (Error 1) = Left "Error: Invalid math syntax"
    | elem rightside [(Error 2),(Error 3)] = Left "Error: Not a polynomial"
    | rightside == (Error 0) = Left "Error: One side empty"
    | otherwise = Right ((finalstep (termify rightside)) == (finalstep (termify leftside)))
    where
        leftside = canonize (compparse e1)
        rightside = canonize (compparse e2)

simplifyAllSides :: String -> [Either String (Set.Set Polynomial)]
simplifyAllSides xs = map simplify (eqToExprs xs [])

checking :: [Either String (Set.Set Polynomial)] -> [Set.Set Polynomial] -> Either String Bool
checking (parsand : toParse) [] = case parsand of
    Left err -> Left err
    Right eq -> checking toParse [eq]
checking (parsand : toParse) xs = case parsand of
    Left err -> Left err
    Right eq | elem eq xs -> checking toParse xs
        | otherwise -> Right False
checking [] xs = Right True

fullComp :: String -> String
fullComp xs = results (checking (simplifyAllSides xs) [])

equal :: String -> Either String Bool
equal xs
    | eq == ("+","No Equal Sign") = Left "Error: Not an identity"
    | otherwise = comp (eq)
    where
        eq = getUntilEqual xs []

results :: Either String Bool -> String
results thing = case thing of
    Left err -> err
    Right ans -> show ans

rationalFormat :: Rational -> String
rationalFormat r
    | denom == 1 = show (numerator r)
    | otherwise = show (numerator r) ++ "/" ++ show (denom)
        where
            denom = denominator r

termtostring :: Polynomial -> String
termtostring (Term (coeff, varset ))
    | vars == [] && coeff < 0 = rationalFormat coeff
    | vars == [] = "+" ++ (rationalFormat coeff)
    | coeff == 1 = "+" ++ (finalvars)
    | coeff == -1 = "-" ++ (finalvars)
    | coeff < 0 = (rationalFormat coeff) ++ (finalvars)
    | otherwise = "+" ++ (rationalFormat coeff) ++ (finalvars)
        where
            vars = Set.toList varset
            finalvars = concatMap varExponent vars

varExponent :: (Expr, Int) -> String
varExponent ((Var var),1) = var
varExponent ((Var var),expo) = var ++ "^" ++ (show expo)

reverseParse :: [Polynomial] -> String
reverseParse eq 
    | head ans == '+' = tail ans
    | otherwise = ans
    where
        ans = (concatMap termtostring (eq))

orderByPower :: Set.Set Polynomial -> String -> [Polynomial]
orderByPower poly vars = map fst (sortBy (flip (comparing snd)) (map (priorityTerm (priorityVar vars)) (Set.toList poly)))

priorityVar :: String -> [(Expr, Int)]
priorityVar xs = zip (map (\x -> Var [x]) reverseOrderedStrings) [0..]
    where
        reverseOrderedStrings = reverse (sort xs)

priorityTerm :: [(Expr, Int)] -> Polynomial -> (Polynomial, Int)
priorityTerm key (Term (coeff,inside)) = (Term (coeff, inside), priorNum)
    where
        realInside = Set.toList inside
        priorNum = sum (map (varPriorNum key) realInside)

varPriorNum :: [(Expr, Int)] -> (Expr, Int) -> Int
varPriorNum key (term, power) = power * (100 + (getRidJust (lookup term key)))

getRidJust :: Maybe Int -> Int
getRidJust (Just x) = x
getRidJust Nothing = 0

simplify :: String -> Either String (Set.Set Polynomial)
simplify xs
    | getUntilEqual xs [] /= ("+","No Equal Sign") = Left "Error: Not an expression"
    | exp == (Error 0) = Left "Error: Empty"
    | exp == (Error 1) = Left "Error: Invalid math syntax"
    | elem exp [(Error 2),(Error 3)] = Left "Error: Not a polynomial"
    | otherwise = Right (finalstep (termify exp))
    where
        exp = canonize (compparse xs)

showSimplify :: Either String (Set.Set Polynomial) -> String-> String
showSimplify xs eq = case xs of
    Left err -> err
    Right expr -> reverseParse (orderByPower expr (getVarsOfTokens (tokenize eq [])))