{-# language ScopedTypeVariables, OverloadedStrings #-}

module Network.Download (
    downloadStrict,
    downloadLazy,
  ) where

import           Control.Exception
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Lazy.UTF8 as UTF8
import           Network.HTTP.Client
import           Network.HTTP.Client.TLS (tlsManagerSettings)
import           Network.HTTP.Types.Header (hUserAgent)
import           Network.HTTP.Types.Status (statusCode)

downloadTimeoutMicros :: Int
downloadTimeoutMicros = 15 * 1000 * 1000

downloadStrict :: String -> IO (Either String String)
downloadStrict url = fmap UTF8.toString <$> downloadLazy url

downloadLazy :: String -> IO (Either String BSL.ByteString)
downloadLazy url = handleHttpException $ do
    req0 <- parseRequest url
    let req = req0 {
            requestHeaders = (hUserAgent, "Nikki-and-the-Robots") :
                filter ((/= hUserAgent) . fst) (requestHeaders req0),
            responseTimeout = responseTimeoutMicro downloadTimeoutMicros
        }
        settings = tlsManagerSettings {
            managerResponseTimeout = responseTimeoutMicro downloadTimeoutMicros
        }
    manager <- newManager settings
    response <- httpLbs req manager
    let code = statusCode (responseStatus response)
    return $ if code == 200
        then Right (responseBody response)
        else Left ("http request failed: " ++ show code)

handleHttpException :: IO (Either String a) -> IO (Either String a)
handleHttpException action =
    action
        `catch` (\(e :: HttpException) -> return $ Left (show e))
        `catch` (\(e :: IOException) -> return $ Left (show e))
