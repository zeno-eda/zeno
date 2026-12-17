module Main where

import System.Directory (listDirectory, doesFileExist)
import System.FilePath ((</>), dropExtension)
import Data.List (sort, isSuffixOf)

main :: IO ()
main = do
    let outPath = "src/Zeno/Semantic/StdLib/Embedded.hs"
    putStrLn $ "Generating " ++ outPath ++ "..."

    stdFiles <- getVhdFiles "lib/std"
    ieeeFiles <- getVhdFiles "lib/ieee"
    
    let allFiles = map (\f -> ("std", f)) stdFiles ++ map (\f -> ("ieee", f)) ieeeFiles
    
    contents <- mapM (\(lib, f) -> do
        text <- readFile ("lib" </> lib </> f)
        let name = dropExtension f
        return (lib, name, text)) allFiles

    let moduleHeader = unlines
            [ "{-# LANGUAGE OverloadedStrings #-}"
            , "-- This file is AUTO-GENERATED. Do not edit!"
            , "module Zeno.Semantic.StdLib.Embedded where"
            , ""
            , "import qualified Data.Text as T"
            , "import qualified Data.Map.Strict as Map"
            , ""
            ]
            
    let mapDef = unlines
            [ "embeddedLibraries :: Map.Map (T.Text, T.Text) T.Text"
            , "embeddedLibraries = Map.fromList"
            , "    [ " ++ generateMapEntries contents
            , "    ]"
            ]

    writeFile outPath (moduleHeader ++ mapDef)
    putStrLn "Done."

getVhdFiles :: FilePath -> IO [FilePath]
getVhdFiles dir = do
    files <- listDirectory dir
    return $ sort $ filter (\f -> ".vhd" `isSuffixOf` f) files

generateMapEntries :: [(String, String, String)] -> String
generateMapEntries [] = ""
generateMapEntries [(lib, name, text)] = formatEntry lib name text
generateMapEntries ((lib, name, text):xs) = formatEntry lib name text ++ "\n    , " ++ generateMapEntries xs

formatEntry :: String -> String -> String -> String
formatEntry lib name text = 
    "((\"" ++ lib ++ "\", \"" ++ name ++ "\"), T.pack " ++ show text ++ ")"
