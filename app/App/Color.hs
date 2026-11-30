{-# LANGUAGE OverloadedStrings #-}
-- | 颜色的定义。

module App.Color where

import Data.Word (Word8)
import Data.Aeson ( FromJSON(..)
                  , withObject
                  , (.:)
                  )

data RgbColor = RgbColor Word8 Word8 Word8
    deriving (Show)

instance FromJSON RgbColor where
    parseJSON v = do
        (a, b, c) <- parseJSON v
        pure $ RgbColor a b c

data CmykColor = CmykColor Word8 Word8 Word8 Word8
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
