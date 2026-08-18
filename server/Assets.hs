{-# LANGUAGE TemplateHaskell #-}

-- | Web UI をバイナリに埋め込む（配布物 1 つで完結させるため）。
module Assets (indexHtml) where

import Data.ByteString (ByteString)
import Data.FileEmbed (embedFile)

indexHtml :: ByteString
indexHtml = $(embedFile "web/index.html")
