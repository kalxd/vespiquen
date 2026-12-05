{-# LANGUAGE TypeApplications #-}
module Main (main) where

import App.Happiny (ColorTerm, writeSampleModuleFile)

import qualified Data.ByteString.Lazy as B
import Data.Aeson (decode)

main :: IO ()
main = do
    let filepath = "external-data/color.json"
    content <- B.readFile filepath
    case decode @[ColorTerm] content of
        Just xs -> do
            writeSampleModuleFile "output-data/sample.rs" xs
            putStrLn "success"
        _ -> putStrLn "解析未成功"
