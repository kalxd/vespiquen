{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
-- | 颜色的定义。

module App.Color ( ColorTerm
                 , writeSampleModuleFile
                 ) where

import Data.Word (Word8)
import Data.Aeson ( FromJSON(..)
                  , withObject
                  , (.:)
                  )
import qualified Data.Text.Lazy as T
import qualified Data.Text.Lazy.IO as TIO
import Data.Foldable (fold)

data RgbColor = RgbColor { red :: Word8
                         , green :: Word8
                         , blue :: Word8
                         }
    deriving (Show)

instance FromJSON RgbColor where
    parseJSON v = do
        (a, b, c) <- parseJSON v
        pure $ RgbColor a b c

data CmykColor = CmykColor { cyan :: Word8
                           , magenta :: Word8
                           , yellow :: Word8
                           , key :: Word8
                           }
    deriving (Show)

instance FromJSON CmykColor where
    parseJSON v = do
        (a, b, c, d) <- parseJSON v
        pure $ CmykColor a b c d

data ColorTerm = ColorTerm { colorId :: Word
                           , rgb :: RgbColor
                           , hex :: String
                           , cmyk :: CmykColor
                           , pinyin :: String
                           , name :: String
                           }
    deriving (Show)

instance FromJSON ColorTerm where
    parseJSON = withObject "color" $ \o -> do
        colorId <- o .: "id"
        rgb <- o .: "RGB"
        hex <- o .: "HEX"
        cmyk <- o .: "CMYK"
        pinyin <- o .: "拼音"
        name <- o .: "名称"
        pure $ ColorTerm colorId rgb hex cmyk pinyin name

type Level = Int

indentLevel :: Level -> T.Text
indentLevel level = fold $ replicate level "\t"

colorTermToText :: Level -> ColorTerm -> T.Text
colorTermToText level term = T.unlines [ indentLevel level <> "StaticCellItem {"
                                       , T.concat [ memberIndent
                                                  , "id: "
                                                  , T.show term.colorId
                                                  , ","
                                                  ]
                                       , T.concat [ memberIndent
                                                  , "name :"
                                                  , T.pack term.name
                                                  , ","
                                                  ]
                                       , T.concat [ memberIndent
                                                  , "rgb: Color::from_rgb_u8("
                                                  , T.show term.rgb.red
                                                  , ", "
                                                  , T.show term.rgb.green
                                                  , ", "
                                                  , T.show term.rgb.blue
                                                  , "),"
                                                  ]
                                       , T.concat [ memberIndent
                                                  , "hex: "
                                                  , T.pack term.hex
                                                  ]
                                       , T.concat [ memberIndent
                                                  , "cmyk: cmyk("
                                                  , T.show term.cmyk.cyan
                                                  , ", "
                                                  , T.show term.cmyk.magenta
                                                  , ", "
                                                  , T.show term.cmyk.yellow
                                                  , ", "
                                                  , T.show term.cmyk.key
                                                  , "),"
                                                  ]
                                       , T.concat [ memberIndent
                                                  , "pinyin: "
                                                  , T.pack term.pinyin
                                                  , ","
                                                  ]
                                       , T.concat [ memberIndent
                                                  , "name: "
                                                  , T.pack term.pinyin
                                                  , ","]
                                       , indentLevel level <> "},"
                                       ]
    where nlvl = level + 1
          memberIndent = indentLevel nlvl

sampleModule :: [ColorTerm] -> T.Text
sampleModule xs = T.unlines $ [ "use crate::module::StaticCellItem;"
                              , "use slint::Color;"
                              , "pub const CELL_ITEMS: [StaticCellItem; " <> T.show size <> "] = ["
                              ] ++ map (colorTermToText 1) xs ++ ["];"]
    where size = length xs

writeSampleModuleFile :: FilePath -> [ColorTerm] -> IO ()
writeSampleModuleFile p xs = TIO.writeFile p $ sampleModule xs
