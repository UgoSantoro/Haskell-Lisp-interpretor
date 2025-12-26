module Hal where
import Lib
import Lispfunc
import Parser
import Data
import Data.List
import Control.Monad
import System.IO
import Text.Printf
import Data.Char

halInterprator :: [String] -> Bool -> IO ()
halInterprator args isinter = do
    allLines <- readFiles args
    let funcs = head (parsefiles allLines)
        valdfuncs = map replaceQuotes funcs
        reslst = concatFunc [] valdfuncs
    if isinter then interpLoop (readFunc reslst)
    else do
        let exec = last reslst
            envfuncs = init reslst
            env = readFunc envfuncs
            toeval = parse (exprToToken exec)
            new = eval env (last toeval)
        if nodeLen new == 2 && getString (firstNodeValue (last toeval)) == "cons"
            then putStrLn (toStringCons new)
        else
            putStrLn (toStringExp new)

interpLoop :: [Symb] -> IO ()
interpLoop env = do
        line <- prompt "> "
        if line == ""
            then interpLoop env
        else if line == "quit"
            then return ()
        else do
            let toeval = parse (exprToToken (replaceQuotes line))
            let new = eval env (head toeval)
            if nodeLen new == 2 && getString (firstNodeValue (head toeval)) == "cons"
                then putStrLn (toStringCons new)
            else
                putStrLn (toStringExp new)
        interpLoop env


readFunc :: [String] -> [Symb]
readFunc [] = []
readFunc (it:lst) = addToSymb (head (parse (exprToToken it))) : readFunc lst

addToSymb :: Exp -> Symb
addToSymb (Node expr) = do
    let valid = tail expr
        value = Node (tail valid)
        command = head valid
    (toStringExp command, value)

prompt :: String -> IO String
prompt text = do
    putStr text
    hFlush stdout
    getLine

expIsA :: Exp -> String
expIsA (Node x) = "Node"
expIsA (Val x) = "Val"

expToValue :: Exp -> Value
expToValue (Val x) = x
expToValue (Node x) = Null

expEqual :: Exp -> Exp -> Bool
expEqual (Node f) (Val s) = False
expEqual (Val f) (Node s) = False
expEqual (Val f) (Val s) = valueEqual f s

valueEqual :: Value -> Value -> Bool
valueEqual (Number f) (Number s) = f == s
valueEqual (Number f) (Boolean s) = False
valueEqual (Number f) (Symbol s) = False
valueEqual (Symbol f) (Symbol s) = f == s
valueEqual (Symbol f) (Number s) = False
valueEqual (Symbol f) (Boolean s) = False
valueEqual (Boolean f) (Boolean s) = f == s
valueEqual (Boolean f) (Symbol s) = False
valueEqual (Boolean f) (Number s) = False
valueEqual _ __ = False

toList :: Exp -> [Exp]
toList (Node x) = x
toList (Val x) = [Val x]

firstNodeValue :: Exp -> Exp
firstNodeValue (Node []) = Val (Number 0)
firstNodeValue (Node x) = head x

lastNode :: Exp -> Exp
lastNode (Node []) = Val (Number 0)
lastNode (Node x) = last x


lastNodeValue :: Exp -> [Exp]
lastNodeValue (Node []) = []
lastNodeValue (Node x) = tail x

nodeLen :: Exp -> Int
nodeLen (Node x) = length x
nodeLen x = 0

addToNode :: Value -> Exp -> Exp
addToNode c (Node x) = Node (Val c : x)

addToNodeEnd :: Exp -> Exp -> Exp
addToNodeEnd c (Node x) = Node (c : x)

evalCommand :: [Symb] -> Value -> Exp -> Exp
evalCommand env (Number c) args = addToNode (Number c) args
evalCommand env (Boolean c) args = addToNode (Boolean c) args
evalCommand env Null args = addToNode Null args
evalCommand env (Symbol name) (Node args)
    | name == "quote" = quote args
    | name == "cons" = cons env args
    | name == "car" = car env args
    | name == "cdr" = cdr env args
    | name == "list" = Node (listE env args)
    | name == "lambda" = quote args
--    | name == "define" = do
--        env = defineSymb env name args
--        let (nm, expr)
    | name == "let" = quote args
    | name == "eq?" = areEqual env args
    | name == "atom?" = atomic env args
    | name == "cond" = cond env args
    | name == "+" = Val (Number (add env args))
    | name == "-" = do
        if ((length args) == 1) then Val (Number (- getInt (eval env (args !! 0)))) else Val (Number (sub env args))
    | name == "*" = Val (Number (mul env args))
    | name == "<" = numberLessThan env args
    | name == ">" = numberSupThan env args
    | name == "div" = Val (Number (divi env args))
    | name == "mod" = Val (Number (modu env args))
    | otherwise = findSymb env name

--defineSymb :: [Symb] -> String -> [Exp] -> Exp
--defineSymb env name args = do
--        env ++ [createSymb name args]
--        return (Val (Symbol name))

createSymb :: String -> Exp -> Symb
createSymb name (Node args) = (name, Node args)
createSymb name (Val args) = (name, (Val args))

findSymb :: [Symb] -> String -> Exp
findSymb [] _ = Val Null
findSymb ((nm, xp) : env) name = do
    if nm == name
        then if nodeLen xp == 1 then firstNodeValue xp else xp
    else
        findSymb env name

eval :: [Symb] -> Exp -> Exp
eval env (Val exp) = do
    if valType exp == "Symbol"
        then evalCommand env exp (Node [])
    else Val exp
eval env (Node []) = Node []
eval env (Node exp) = do
    let lst = Node (tail exp)
        command = head exp
    if expIsA command == "Val"
        then evalCommand env (expToValue command) lst
    else do
        let res = eval env command
        if expIsA res == "Val"
            then evalCommand env (expToValue res) lst
        else Node exp

add :: [Symb] -> [Exp] -> Int
add env [] = 0
add env lst = (getInt (eval env (head lst))) + (add env (tail lst))

sub :: [Symb] -> [Exp] -> Int
sub env [] = 0
sub env lst = (getInt (eval env (head lst))) - (sub env (tail lst))

mul :: [Symb] -> [Exp] -> Int
mul env [] = 1
mul env lst = (getInt (eval env (head lst))) * (mul env (tail lst))

divi :: [Symb] -> [Exp] -> Int
divi env [] = 1
divi env lst = do
    let frst = (getInt (eval env (head lst)))
        res = (divi env (tail lst))
    if (res == 0)
        then 1
    else do
        quot frst res

modu :: [Symb] -> [Exp] -> Int
modu env [] = 0
modu env args = do
    if ((length args) /= 2)
        then 0
    else do
        let frst = eval env (head args)
            lst = eval env (last args)
        if (expIsA frst) /= "Val" && (expIsA lst) /= "Val"
            then 0
        else do
            let pre = getInt frst
                sec = getInt lst
            if (sec > 0) then (pre `mod` sec) else 0

areEqual :: [Symb] -> [Exp] -> Exp
areEqual env [] = Val (Boolean False)
areEqual env args = do
    if ((length args) /= 2)
        then Val (Boolean False)
    else do
        let frst = eval env (head args)
            lst = eval env (last args)
        if (expIsA frst) == "Node" && (expIsA lst) == "Node"
            then Val (Boolean (((nodeLen frst) == 0) && ((nodeLen lst) == 0)))
        else Val (Boolean (expEqual frst lst))

atomic :: [Symb] -> [Exp] -> Exp
atomic env [] = Val (Boolean False)
atomic env args = do
    if ((length args) /= 1)
        then Val (Boolean False)
    else do
        let frst = eval env (head args)
        if (expIsA frst) == "Node"
            then Val (Boolean ((nodeLen frst) == 0))
        else Val (Boolean (True))

cond :: [Symb] -> [Exp] -> Exp
cond env [] = Val (Number 0)
cond env args = do
    let stud = eval env (head args)
        nexlst = (tail args)
    if (nodeLen stud /= 2)
        then cond env nexlst
    else if (valueEqual (expToValue (firstNodeValue stud)) (Boolean True)) then eval env (lastNode stud) else cond env nexlst

numberLessThan :: [Symb] -> [Exp] -> Exp
numberLessThan env [] = Val (Boolean False)
numberLessThan env args = do
    if ((length args) /= 2)
        then Val (Boolean False)
    else do
        let frst = eval env (head args)
            lst = eval env (last args)
        if (expIsA frst) /= "Val" && (expIsA lst) /= "Val"
            then Val (Boolean False)
        else do
            let pre = getInt frst
                sec = getInt lst
            Val (Boolean (pre < sec))

numberSupThan :: [Symb] -> [Exp] -> Exp
numberSupThan env [] = Val (Boolean False)
numberSupThan env args = do
    if ((length args) /= 2)
        then Val (Boolean False)
    else do
        let frst = eval env (head args)
            lst = eval env (last args)
        if (expIsA frst) /= "Val" && (expIsA lst) /= "Val"
            then Val (Boolean False)
        else do
            let pre = getInt frst
                sec = getInt lst
            Val (Boolean (pre > sec))

cons :: [Symb] -> [Exp] -> Exp
cons env [] = Node []
cons env args = do
    if ((length args) /= 2)
        then Node []
    else do
        let frst = eval env (head args)
            lst = eval env (last args)
        if (expIsA frst) == "Val" && (expIsA lst) == "Node"
            then addToNodeEnd frst lst
        else do Node [frst, lst]

car :: [Symb] -> [Exp] -> Exp
car env [] = Node []
car env args = do
    if ((length args) /= 1)
        then (Val (Number 0))
    else do
        let frst = eval env (head args)
        if (expIsA frst) == "Node"
            then firstNodeValue frst
        else do (Val (Number 0))

cdr :: [Symb] -> [Exp] -> Exp
cdr env [] = Node []
cdr env args = do
    if ((length args) /= 1)
        then Node [(Val (Number 0))]
    else do
        let frst = eval env (head args)
        if (expIsA frst) /= "Node" then
             Node [(Val (Number 0))]
        else do
            let ret = lastNodeValue frst
            if ((length ret) == 1)
                then head ret
            else do
                Node ret

listE :: [Symb] -> [Exp] -> [Exp]
listE env [] = []
listE env exp = do
    let frst = eval env (head exp)
    frst : listE env (tail exp)

{-
execute :: String -> [String] -> IO ()
execute str lstarg = case () of
    () | str == "quote" -> returnIt (head lstarg)
        | head str == chr 39 -> print (tail str)
        | str == "+" -> print (sum (map (read::String->Int) lstarg))
    -- | str == "cons" -> printf "(%s" (createPair lstarg)
        | otherwise -> printf "*** ERROR : variable %s is not bound.\n" str-}
