{-# LANGUAGE TypeApplications #-}
module Main (main) where

import App.Color (ColorTerm)

import qualified Data.ByteString.Lazy as B
import Data.Aeson (decode)

main :: IO ()
main = do
    let filepath = "external-data/color.json"
    content <- B.readFile filepath
    case decode @[ColorTerm] content of
        Just xs -> print xs
        _ -> putStrLn "解析未成功"
