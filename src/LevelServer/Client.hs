{-# language ScopedTypeVariables #-}

module LevelServer.Client where

import           Codec.Archive.Zip (Archive(..), Entry(..), fromEntry, toArchiveOrFail)
import           Control.Exception
import qualified Data.ByteString.Lazy as BSL
import           Data.List (isSuffixOf)
import qualified Data.Set as Set
import           Network.Client.Exceptions
import           Network.Download
import           System.Directory
import           System.FilePath
import           Text.Logging

import           Base
import           Editor.Pickle.LevelFile
import           LevelServer.Configuration
import           Utils

downloadedLevels :: Application -> Play -> Int -> Parent -> AppState
downloadedLevels app play ps parent = NoGUIAppState $ io $ do
    levels <- lookupDownloadedLevels
    highScores <- getHighScores
    return $ menuAppState app (NormalMenu (p "downloaded levels") Nothing) (Just parent) (
        MenuItem (p "download new levels") (downloadNewLevels app . this) :
        map (mkLevelItem highScores) levels ++
        []) ps
  where
    this ps = downloadedLevels app play ps parent
    mkLevelItem :: Scores -> LevelFile -> MenuItem
    mkLevelItem highScores file =
        let label = showLevelForMenu highScores file
        in MenuItem label (\ ps -> play (this ps) file)

lookupDownloadedLevels :: IO [LevelFile]
lookupDownloadedLevels = do
    path <- getDownloadedLevelsPath
    mapM (mkUserLevel path . (path </>)) =<< getFiles path (Just ".nl")

getDownloadedLevelsPath :: IO FilePath
getDownloadedLevelsPath = do
    p <- (</> "downloadedLevels") <$> getAppUserDataDirectory "nikki-free-levels"
    createDirectoryIfMissing True p
    return p

downloadNewLevels :: Application -> AppState -> AppState
downloadNewLevels app follower =
    appState (busyMessage $ p "downloading levels...") $ io $ networkTry app follower $ do
        dir <- getDownloadedLevelsPath
        logg Info ("downloading " ++ communityLevelsArchiveUrl)
        eContent <- downloadLazy communityLevelsArchiveUrl
        case eContent of
            Left errorMsg ->
                throwIO (DownloadException communityLevelsArchiveUrl errorMsg)
            Right content -> do
                count <- extractLevelsArchive dir content
                return $ message app [p ("Downloaded " ++ show count ++ " community levels.")] follower

extractLevelsArchive :: FilePath -> BSL.ByteString -> IO Int
extractLevelsArchive dir content =
    case toArchiveOrFail content of
        Left err ->
            throwIO (DownloadException communityLevelsArchiveUrl ("invalid zip archive: " ++ err))
        Right archive -> do
            let entries =
                    [ (name, entry)
                    | entry <- zEntries archive
                    , Just name <- [extractCommunityLevelName (eRelativePath entry)]
                    ]
                nameSet = Set.fromList (map fst entries)
                pairedEntries = filter (isPairedLevelFile nameSet . fst) entries
                levelCount = length [() | (name, _) <- pairedEntries, ".nl" `isSuffixOf` name]
            if levelCount == 0
                then throwIO (DownloadException communityLevelsArchiveUrl "no community levels found in archive")
                else do
                    mapM_ (writeEntry dir) pairedEntries
                    return levelCount
  where
    writeEntry targetDir (name, entry) = do
        let dest = targetDir </> name
            tmp = dest <.> "tmp"
        BSL.writeFile tmp (fromEntry entry)
        renameFile tmp dest

extractCommunityLevelName :: FilePath -> Maybe FilePath
extractCommunityLevelName entry =
    case splitOnSlash entry of
        [_root, archiveDir, name]
            | archiveDir == communityLevelsArchiveDir
            , isSafeLevelFile name -> Just name
        _ -> Nothing

splitOnSlash :: String -> [String]
splitOnSlash s = case break (== '/') s of
    (chunk, []) -> [chunk]
    (chunk, _ : rest) -> chunk : splitOnSlash rest

isSafeLevelFile :: FilePath -> Bool
isSafeLevelFile name =
    not (null name)
        && name /= "."
        && name /= ".."
        && not ('\\' `elem` name)
        && not ('\0' `elem` name)
        && (".nl" `isSuffixOf` name || ".nl.meta" `isSuffixOf` name)

isPairedLevelFile :: Set.Set FilePath -> FilePath -> Bool
isPairedLevelFile nameSet name
    | ".nl.meta" `isSuffixOf` name =
        let nlName = take (length name - length (".meta" :: String)) name
        in Set.member nlName nameSet
    | ".nl" `isSuffixOf` name =
        Set.member (name ++ ".meta") nameSet
    | otherwise = False


-- * level sharing

-- | Directs players to submit levels via GitHub instead of the retired level server.
uploadLevel :: Application -> Parent -> LevelFile -> Int -> AppState
uploadLevel app parent file =
    menuAppState app (NormalMenu (p "share level") (Just text)) (Just parent) (
        MenuItem (p "open community levels repo (opens in browser)") (openLevelsRepo app . this) :
        MenuItem (p "read the license (opens in browser)") (openLicense app . this) :
        MenuItem (p "back") (const parent) :
        [])
  where
    text =
        p "The old level server is offline. To share this level under CC-BY-3.0, open a pull request or issue with your .nl and .nl.meta files from:"
        <> pVerbatim (" " ++ getAbsoluteFilePath file)
    this = uploadLevel app parent file

openLevelsRepo :: Application -> AppState -> AppState
openLevelsRepo app follower =
    openUrl app communityLevelsRepoUrl follower

-- | opens the level license in a browser and returns to the given state
openLicense :: Application -> AppState -> AppState
openLicense app follower =
    openUrl app levelServerLicenseUrl follower
