module Main where

import System.Environment
import System.Info (os)
import Data.List

--separators = [("mingw32", ';'), ("linux", ':')]

separator = if os == "mingw32" then ';' else ':'

main = do
    --env <- getEnv "PATH"
    --pStrings $ split separator env
    print $ joinPath ["a", "b", "c"]
    print $ joinPath ["a", "b"]
    print $ joinPath ["a"]
    print $ joinPath []

    print $ splitStr ";" "a::b::c"
    print $ splitStr "::" "a::b::c"
    print $ splitStr ":" "a::b::c"
    print $ splitStr "" "a::b::c"
    print $ splitStr "" ""


splitPath = split separator

joinPath [] = ""
joinPath [x] = x
joinPath (p:ps) = p ++ [separator] ++ joinPath ps

-- -----------------------------------------------------------------------------

pStrings [] = return ()
pStrings (s:ss) = putStrLn s >> pStrings ss

-- split sep text = undefined
split :: Eq a => a -> [a] -> [[a]]
split sep [] = [[]]
split sep (c:cs) =
    if c == sep
        then [] : splitted
        else (c: head splitted): tail splitted
    where
        splitted = split sep cs

extractMaybe :: Maybe a -> a -> a
extractMaybe m defaultValue =
    case m of
        (Just x) -> x
        Nothing -> defaultValue


splitL :: Eq a => [a] -> [a] -> [[a]]
splitL sep [] = [[]]
splitL [] lst@(c:cs) = map (: []) lst
splitL sep lst@(c:cs) =
    if isPrefixOf sep lst
        then [] : splitL sep (drop (length sep) lst)
        else (c: head rest): tail rest
    where
        rest = splitL sep cs


splitStr = splitL :: String -> String -> [String]