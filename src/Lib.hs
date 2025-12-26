module Lib where
import System.Environment
import System.Exit
import System.IO

import Control.Monad
import Text.Printf

import Data.Char
import Data.List as DList
import Data.Text as DText

removeItem :: String -> [String] -> [String]
removeItem _ []                 = []
removeItem x (y:ys) | x == y    = removeItem x ys
                    | otherwise = y : removeItem x ys

removeUselessSpace :: String -> String
removeUselessSpace = DList.foldr go ""
    where
        go x acc = x:if x == ' ' then DList.dropWhile (' ' ==) acc else acc

position :: Eq a => a -> [a] -> Int
position i xs =
    case i `elemIndex` xs of
        Just n -> n
        Nothing -> -1

deleteN :: Int -> [a] -> [a]
deleteN _ []     = []
deleteN i (a:as)
   | i == 0    = as
   | otherwise = a : deleteN (i-1) as

replaceStr :: String -> String -> String -> String
replaceStr [] old new = []
replaceStr str old new = loop str
    where
        loop [] = []
        loop str =
            let (prefix, rest) = DList.splitAt n str
            in
                if old == prefix
                then new ++ loop rest
                else DList.head str : loop (DList.tail str)
        n = DList.length old

mysplit :: String -> Char -> [String]
mysplit [] delim = [""]
mysplit (c:cs) delim
    | c == delim = "" : rest
    | otherwise = (c : DList.head rest) : DList.tail rest
    where
        rest = mysplit cs delim

slice :: Int -> Int -> Text -> Text
slice a b text = takeEnd a (DText.take b text)

findChar :: String -> Char -> Int
findChar [] to = 0
findChar (x:xs) to = if x == to
                    then 1
                    else 1 + findChar xs to

remove :: String -> String -> String
remove y xs = [ x | x <- xs, x `notElem` y ]

exitWithErrorMessage :: String -> ExitCode -> IO a
exitWithErrorMessage str e = hPutStrLn stderr str >> exitWith e

exitResourceMissing :: IO a
exitResourceMissing = exitWithErrorMessage "Resource missing" (ExitFailure 84)

exitNoFile :: IO a
exitNoFile = exitWithErrorMessage "No File" (ExitFailure 84)
