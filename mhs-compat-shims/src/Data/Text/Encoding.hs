module Data.Text.Encoding
  ( decodeUtf8
  , decodeUtf8'
  , decodeUtf8With
  , encodeUtf8
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as T
import Data.Text.Encoding.Error (decodeUtf8', decodeUtf8With, strictDecode)

decodeUtf8 :: BS.ByteString -> T.Text
decodeUtf8 = decodeUtf8With strictDecode

encodeUtf8 :: T.Text -> BS.ByteString
encodeUtf8 = LBS.toStrict . Builder.toLazyByteString . Builder.stringUtf8 . T.unpack
