
module LevelServer.Configuration where


import Data.Version

import Network.Client

import LevelServer.Types


communityLevelsRepoUrl :: String
communityLevelsRepoUrl = "https://github.com/FOSSAIDev/nikki-levels"

communityLevelsArchiveUrl :: String
communityLevelsArchiveUrl =
    communityLevelsRepoUrl ++ "/archive/refs/heads/master.zip"

communityLevelsArchiveDir :: String
communityLevelsArchiveDir = "community-levels"

levelServerHost :: String
levelServerHost = "joyridelabs.de"

levelServerPort :: Num n => n
levelServerPort = case showVersion (protocolVersion (undefined :: ClientToServer)) of
    "0.1" -> 8143
    "0.2" -> 8144
    "0.3" -> 8145
    x -> error ("unknown version: " ++ x)

levelServerLicenseUrl :: String
levelServerLicenseUrl = "http://creativecommons.org/licenses/by/3.0/"
