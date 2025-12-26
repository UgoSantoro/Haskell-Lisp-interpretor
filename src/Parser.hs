module Parser where
import Data
import Lib
import System.Directory

boolFromIO :: IO Bool -> Bool
boolFromIO = boolFromIO

checkFileParse :: [FilePath] -> [String]
checkFileParse [] = []
checkFileParse (it : lst) = do
    let x = boolFromIO (doesFileExist it)
    if x then it : checkFileParse lst else checkFileParse lst

readFiles :: [FilePath] -> IO String
readFiles = fmap concat . mapM readFile

parseh :: [String] -> [Exp] -> (Exp, [String])
parseh [] as = (Node as, [])
parseh (it : lst) retlst
    | it == "(" = let (a, lst') = parseh lst [] in parseh lst' (retlst ++ [a])
    | it == ")" = (Node retlst, lst)
    | otherwise = parseh lst (retlst ++ [Val (readVar it)])

readVar :: String -> Value
readVar token
    | isNumber token = Number (read token :: Int)
    | "#t" == token = Boolean True
    | "#f" == token = Boolean False
    | otherwise = Symbol token

parse :: [String] -> [Exp]
parse xs = let (Node as, _) = parseh xs [] in as


readmyfile :: String -> String
readmyfile str = concat (lines str)

parsefiles :: String -> [[String]]
parsefiles text = do
    let ress = removeUselessSpace text
        res = lines ress
        valid = filter (not . null) res
    return valid

concatFunc :: [String] -> [String] -> [String]
concatFunc lst [] = lst
concatFunc [] (it:lst) = concatFunc [it] lst
concatFunc retlst (it:lst) = do
    if head it == '('
        then do
            concatFunc (retlst ++ [it]) lst
    else do
        let lastret = last retlst
            res = lastret ++ it
        concatFunc ((init retlst) ++ [res]) lst

exprToToken :: String -> [String]
exprToToken expr = filter (not . null) (head (tokenize expr))


replaceQuotes :: String -> String
replaceQuotes str = do
    let pos = position '\'' str
    if pos == -1
        then str
    else do
        let (beg,end) = splitAt pos str
            newend = (replaceOneQuote (tail end) 0)
        replaceQuotes (beg ++ "(quote " ++ newend)

replaceOneQuote :: String -> Int -> String
replaceOneQuote [] cnt = ")"
replaceOneQuote (chr : str) cnt
    | cnt == 1 && chr == ')' = chr : (')' : str)
    | chr == '(' = chr : replaceOneQuote str (cnt + 1)
    | otherwise = chr : replaceOneQuote str cnt


tokenize :: String -> [[String]]
tokenize expr = do
    let nexpr = (replaceStr expr "(" " ( ")
        nnexpr = replaceStr nexpr ")" " ) "
    return (mysplit nnexpr ' ')


symbolCharacters :: String
symbolCharacters = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_!?-+*/%<>#"

numberCharacters :: String
numberCharacters = "0123456789."

isSymbolCharacter :: Char -> Bool
isSymbolCharacter ch = ch `elem` symbolCharacters

isNumberCharacter :: Char -> Bool
isNumberCharacter ch = ch `elem` numberCharacters

isSymbol :: String -> Bool
isSymbol = all isSymbolCharacter

isNumber :: String -> Bool
isNumber = all isNumberCharacter
