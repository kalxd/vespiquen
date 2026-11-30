module Main (main) where

main :: IO ()
main = do
    let filepath = "external-data/color.json"
    content <- readFile filepath
    putStrLn content
