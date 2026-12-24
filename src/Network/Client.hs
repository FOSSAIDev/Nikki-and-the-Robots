{-# language MultiParamTypeClasses, DeriveDataTypeable, ScopedTypeVariables #-}

{-# OPTIONS_GHC -fno-warn-warnings-deprecations #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Network.Client where

-- !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1!!!11!!!
-- this module is used by the level server and
-- shouldn't import Utils or Base or anything similar.
-- !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1!!!11!!!

import           Control.DeepSeq
import           Control.Exception
import           Control.Monad.Trans.Except
import           Data.Binary
import           Data.BinaryCom
import           Data.Typeable
import           Data.Version
import           Network.Socket hiding (Debug)
import           System.IO (IOMode(ReadWriteMode))
import           System.Timeout (timeout)
import           Text.Logging

-- !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1!!!11!!!
-- this module is used by the level server and
-- shouldn't import Utils or Base or anything similar.
-- !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!1!!!11!!!


class (Binary p, NFData p) => Protocol p where
    protocolVersion :: p -> Version -- phantom values
    -- | useful for anonymized logging
    showAnonymized :: p -> String

-- | Keep the original wire format while avoiding a duplicate 'Binary Version'
-- instance in binary >= 0.8.
newtype ProtocolVersion = ProtocolVersion Version
  deriving (Show, Eq, Ord)

instance NFData ProtocolVersion where
    rnf (ProtocolVersion version) = rnf version

instance Binary ProtocolVersion where
    put (ProtocolVersion (Version a b)) = putWord8 143 >> put a >> put b
    get = do
        143 <- getWord8
        a <- get
        b <- get
        return $ ProtocolVersion $ Version a b


-- | Can throw IOException, Timeout, and ErrorCall
askServer :: forall a b . (Protocol a, Protocol b, Show a, Show b) =>
    String -> PortNumber -> a -> ExceptT String IO b
askServer host port msg = ExceptT $ do
    addrs <- getAddrInfo (Just defaultHints { addrSocketType = Stream }) (Just host) (Just (show port))
    addr <- case addrs of
        a : _ -> return a
        [] -> throwIO (userError ("could not resolve host: " ++ host))
    h <- bracketOnError (openSocket addr) close $ \ sock -> do
        mConn <- timeout (connectTimeout * 10 ^ (6 :: Int)) $
            connect sock (addrAddress addr)
        maybe (throwIO Timeout) return mConn
        socketToHandle sock ReadWriteMode
    bc <- binaryCom h
    flushAfter bc $ \ bc -> do
        send bc $ ProtocolVersion $ protocolVersion msg
        send bc msg
    logg Debug ("sent: " ++ show msg ++ " on port " ++ show port)
    answer <- deepseqIOId =<< receiveTO bc
    logg Debug ("received: " ++ show answer)
    return answer

deepseqIOId :: NFData a => a -> IO a
deepseqIOId r = deepseq r () `seq` return r


-- | in seconds
connectTimeout :: Int
connectTimeout = 10

-- | in seconds
receiveTimeout :: Int
receiveTimeout = 10

receiveTO bc = do
    mr <- timeout (receiveTimeout * 10 ^ (6 :: Int)) $ deepseqIOId =<< receive bc
    maybe (throwIO Timeout) return mr

data Timeout = Timeout
  deriving (Show, Typeable)

instance Exception Timeout
