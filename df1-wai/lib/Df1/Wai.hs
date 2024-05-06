{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Df1.Wai (request, response) where

import Data.Functor
import Data.Maybe
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Df1
import Network.HTTP.Types
import Network.Wai

request :: Request -> [(Key, Value)]
request r =
   mconcat
      [ maybeToList $
         requestHeaderHost r <&> \x ->
            ("host", value (T.decodeUtf8 x))
      ,
         [ ("method", value (T.decodeUtf8 (requestMethod r)))
         , ("path", value (T.intercalate "/" (pathInfo r)))
         , ("query", value (T.decodeUtf8 (renderQuery False (queryString r))))
         ,
            ( "http"
            , let HttpVersion mj mn = httpVersion r
              in  value $ (shows mj . showChar '.' . shows mn) ""
            )
         ]
      , maybeToList $
         requestHeaderReferer r <&> \x ->
            ("referer", value (T.decodeUtf8 x))
      , maybeToList $
         requestHeaderUserAgent r <&> \x ->
            ("user-agent", value (T.decodeUtf8 x))
      ,
         [ ("secure", value (isSecure r))
         ,
            ( "body-length"
            , case requestBodyLength r of
               ChunkedBody -> "chunked"
               KnownLength x -> value x
            )
         , ("peer", value (show (remoteHost r)))
         ]
      ]

response :: Response -> [(Key, Value)]
response r =
   [ ("status", value (statusCode (responseStatus r)))
   ]
