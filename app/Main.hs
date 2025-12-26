module Main where
import System.Environment
import System.Exit
import Lib
import System.Directory
import Hal

main :: IO ()
main = do
    args <- getArgs
    case () of
        () | null args -> interpLoop []
            | otherwise -> do
            let pos = position "-i" args
            if pos == -1
                then halInterprator args False
                else do
                    let withoutI = (removeItem "-i" args)
                    x <- allFilesPresent withoutI
                    if x then halInterprator withoutI True
                        else exitNoFile


allFilesPresent files = do bools <- mapM doesFileExist files
                           return $ foldr (&&) True bools
