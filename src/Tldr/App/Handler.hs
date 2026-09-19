{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE BangPatterns    #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Tldr.App.Handler
  ( UpdateError(..)
  , handleAboutFlag
  , retriveLocale
  , checkLocale
  , englishViewOptions
  , getCheckDirs
  , pageExists
  , getPagePath
  , updateTldrPages
  , updateTldrPagesFrom
  , promoteCacheWith
  , renderUpdateError
  , handleTldrOpts
  ) where

import Control.Exception
  ( SomeAsyncException
  , IOException
  , SomeException
  , catch
  , fromException
  , mask_
  , throwIO
  , try
  )
import Data.Char (toLower)
import qualified Data.ByteString.Lazy as BL
import Data.List (find, intercalate, isPrefixOf, isSuffixOf, sort)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Version (showVersion)
import Data.Time.Clock
import Control.Monad (when)
import Options.Applicative
import Paths_tldr (version)
import System.Directory
  ( XdgDirectory(..)
  , createDirectory
  , createDirectoryIfMissing
  , removePathForcibly
  , removeFile
  , doesFileExist
  , doesDirectoryExist
  , doesPathExist
  , getModificationTime
  , getXdgDirectory
  , listDirectory
  , renameDirectory
  )
import System.Environment (lookupEnv, getExecutablePath)
import System.Exit (exitFailure)
import System.FilePath
  ((<.>), (</>), splitDirectories, takeDirectory, takeExtension, takeFileName)
import System.IO (hClose, hPutStrLn, openTempFile, stderr, stdout)
import Network.HTTP.Simple
import Codec.Archive.Zip
import Tldr
import Tldr.App.Constant
import Tldr.Types

data UpdateError
  = DownloadError String
  | HttpStatusError Int
  | ArchiveError String
  | FileSystemError String
  deriving (Eq, Show)

handleAboutFlag :: IO ()
handleAboutFlag = do
  path <- getExecutablePath
  let content =
        unlines
          [ path <> " v" <> showVersion version
          , "Copyright (C) 2017 Sibi Prabakaran"
          , "Source available at https://github.com/psibi/tldr-hs"
          ]
  putStr content

retriveLocale :: IO Locale
retriveLocale = do
  lang <- lookupEnv "LANG"
  pure $ computeLocale lang

checkLocale :: Locale -> Bool
checkLocale English = True
checkLocale _ = False

englishViewOptions :: ViewOptions -> ViewOptions
englishViewOptions xs = xs { languageOption = Just "en_US.utf8" }

handleTldrOpts :: TldrOpts -> IO ()
handleTldrOpts opts@TldrOpts {..} =
  case tldrAction of
    UpdateIndex -> updateTldrPages
    About -> handleAboutFlag
    ViewPage voptions pages -> do
      shouldPerformUpdate <- updateNecessary opts
      when shouldPerformUpdate $ do
        updateResult <- tryUpdateTldrPages
        case updateResult of
          Right () -> pure ()
          Left updateError -> do
            dataDir <- getXdgDirectory XdgData tldrDirName
            cacheExists <- doesDirectoryExist dataDir
            if cacheExists
              then
                hPutStrLn
                  stderr
                  ("Could not update tldr pages; using existing cache: " ++
                   renderUpdateError updateError)
              else reportUpdateError updateError
      let npage = intercalate "-" pages
      locale <-
        case languageOption voptions of
          Nothing -> retriveLocale
          Just lg -> pure $ computeLocale (Just lg)
      fname <- getPagePath locale npage (getCheckDirs voptions)
      case fname of
        Just path -> do
          defColor <- getNoColorEnv
          let color = fromMaybe defColor colorSetting
          renderPage path stdout color
        Nothing ->
          if checkLocale locale
            then do
              hPutStrLn stderr ("No tldr entry for " <> unwords pages)
              exitFailure
            else handleTldrOpts
                   (opts
                      { tldrAction =
                          ViewPage (englishViewOptions voptions) pages
                      })

updateNecessary :: TldrOpts -> IO Bool
updateNecessary TldrOpts{..} = do
  dataDir <- getXdgDirectory XdgData tldrDirName
  dataDirExists <- doesDirectoryExist dataDir
  if not dataDirExists
    then return True
    else do
      lastCachedTime <- getModificationTime dataDir
      currentTime <- getCurrentTime
      let diffExceedsLimit limit
            = currentTime `diffUTCTime` lastCachedTime
              > fromIntegral limit * nominalDay
      return $ maybe False diffExceedsLimit autoUpdateInterval

updateTldrPages :: IO ()
updateTldrPages = do
  result <- tryUpdateTldrPages
  case result of
    Left updateError -> reportUpdateError updateError
    Right () -> pure ()

tryUpdateTldrPages :: IO (Either UpdateError ())
tryUpdateTldrPages = do
  dataDir <- getXdgDirectory XdgData tldrDirName
  putStrLn $ "Downloading tldr pages to " ++ dataDir
  updateTldrPagesFrom dataDir downloadTldrPages

reportUpdateError :: UpdateError -> IO a
reportUpdateError updateError = do
  hPutStrLn stderr ("Could not update tldr pages: " ++ renderUpdateError updateError)
  exitFailure

updateTldrPagesFrom
  :: FilePath
  -> IO (Either UpdateError (Int, BL.ByteString))
  -> IO (Either UpdateError ())
updateTldrPagesFrom dataDir download = do
  recoveryResult <- tryFileSystem (recoverBackup dataDir)
  case recoveryResult of
    Left fileError -> pure (Left fileError)
    Right () -> updateFromDownload dataDir download

updateFromDownload
  :: FilePath
  -> IO (Either UpdateError (Int, BL.ByteString))
  -> IO (Either UpdateError ())
updateFromDownload dataDir download = do
  downloadResult <- download
  case downloadResult of
    Left updateError -> pure (Left updateError)
    Right (status, body)
      | status < 200 || status >= 300 -> pure (Left (HttpStatusError status))
      | otherwise -> do
          -- Archive fields (notably decoded filenames) are lazy. Protect their
          -- validation as well as extraction, rather than only the ZIP decoder.
          result <- trySynchronous $
            case toArchiveOrFail body of
              Left archiveError -> pure (Left (ArchiveError archiveError))
              Right archive -> installArchive dataDir archive
          pure $ either (Left . classifyExtractionError) id result

downloadTldrPages :: IO (Either UpdateError (Int, BL.ByteString))
downloadTldrPages = do
  result <- try (httpLBS (parseRequest_ pagesUrl))
  case result of
    Left (httpError :: HttpException) ->
      pure (Left (DownloadError (show httpError)))
    Right response ->
      pure (Right (getResponseStatusCode response, getResponseBody response))

installArchive :: FilePath -> Archive -> IO (Either UpdateError ())
installArchive dataDir archive =
  case mapM (\root -> findPageIn root archiveFiles) requiredPageRoots of
    Nothing -> pure (Left (ArchiveError "archive does not contain all required page directories"))
    Just expectedPages -> do
      prepareResult <- tryFileSystem (prepareStaging dataDir)
      case prepareResult of
        Left fileError -> pure (Left fileError)
        Right stagingDir -> do
          extractResult <-
            trySynchronous
              (extractFilesFromArchive [OptDestination stagingDir] archive)
          case extractResult of
            Left extractError -> do
              ignoreFileSystem (removePathForcibly stagingDir)
              pure (Left (classifyExtractionError extractError))
            Right () -> do
              verifyResult <-
                tryFileSystem
                  (and <$> mapM (doesFileExist . (stagingDir </>)) expectedPages)
              case verifyResult of
                Left fileError -> do
                  ignoreFileSystem (removePathForcibly stagingDir)
                  pure (Left fileError)
                Right False -> do
                  ignoreFileSystem (removePathForcibly stagingDir)
                  pure (Left (ArchiveError "archive extraction produced no usable pages"))
                Right True -> promoteCache dataDir stagingDir
  where
    archiveFiles = filesInArchive archive

requiredPageRoots :: [[FilePath]]
requiredPageRoots =
  map
    (splitDirectories . ("pages" </>))
    ["common", "linux", "osx", "windows", "sunos"]

findPageIn :: [FilePath] -> [FilePath] -> Maybe FilePath
findPageIn root = find isPage
  where
    isPage path = root `isPrefixOf` splitDirectories path && takeExtension path == ".md"

prepareStaging :: FilePath -> IO FilePath
prepareStaging dataDir = do
  let parentDir = takeDirectory dataDir
  createDirectoryIfMissing True parentDir
  stagingDir <- uniqueSiblingPath dataDir ".new"
  createDirectory stagingDir
  pure stagingDir

promoteCache :: FilePath -> FilePath -> IO (Either UpdateError ())
promoteCache = promoteCacheWith renameDirectory

-- The rename operation is injectable so tests can fail promotion and rollback
-- deterministically, without relying on permissions or timing.
promoteCacheWith
  :: (FilePath -> FilePath -> IO ())
  -> FilePath
  -> FilePath
  -> IO (Either UpdateError ())
promoteCacheWith rename dataDir stagingDir = mask_ $ do
  backupResult <- tryFileSystem $ do
    backupRoot <- uniqueSiblingPath dataDir ".old"
    createDirectory backupRoot
    writeFile (backupRoot </> backupMarker) "tldr-hs cache transaction\n"
    pure backupRoot
  case backupResult of
    Left fileError -> do
      ignoreFileSystem (removePathForcibly stagingDir)
      pure (Left fileError)
    Right backupRoot -> do
      let backupDir = backupRoot </> "cache"
      promotionResult <- tryFileSystem $ do
        cacheExists <- doesPathExist dataDir
        when cacheExists (rename dataDir backupDir)
        rename stagingDir dataDir
      case promotionResult of
        Right () -> do
          ignoreFileSystem (removePathForcibly backupRoot)
          pure (Right ())
        Left promotionError -> do
          rollbackResult <- tryFileSystem (restoreBackup rename dataDir backupDir)
          ignoreFileSystem (removePathForcibly stagingDir)
          case rollbackResult of
            Right () -> do
              -- Another updater may have installed a cache meanwhile. Never
              -- delete our backup unless it was actually restored.
              backupRemains <- doesDirectoryExist backupDir
              when (not backupRemains) $
                ignoreFileSystem (removePathForcibly backupRoot)
              pure (Left promotionError)
            Left rollbackError ->
              pure
                (Left
                   (FileSystemError
                      (renderUpdateError promotionError ++
                       "; rollback also failed: " ++ renderUpdateError rollbackError)))

backupMarker :: FilePath
backupMarker = ".tldr-hs-backup-v1"

recoverBackup :: FilePath -> IO ()
recoverBackup dataDir = do
  let parentDir = takeDirectory dataDir
      cacheName = takeFileName dataDir
  createDirectoryIfMissing True parentDir
  cacheExists <- doesPathExist dataDir
  when (not cacheExists) $ do
    siblings <- sort <$> listDirectory parentDir
    backupDir <-
      findExistingDirectory
        parentDir
        (\path -> cacheName `isPrefixOf` path && ".old" `isSuffixOf` path)
        siblings
    case backupDir of
      Just path -> renameDirectory (path </> "cache") dataDir
      Nothing -> pure ()

findExistingDirectory
  :: FilePath
  -> (FilePath -> Bool)
  -> [FilePath]
  -> IO (Maybe FilePath)
findExistingDirectory _ _ [] = pure Nothing
findExistingDirectory parentDir matches (path:paths)
  | matches path = do
      let fullPath = parentDir </> path
      -- A filename prefix is not evidence of ownership: an unrelated sibling
      -- such as tldr-notes.old must never be moved or deleted by recovery.
      marked <- doesFileExist (fullPath </> backupMarker)
      hasCache <- doesDirectoryExist (fullPath </> "cache")
      if marked && hasCache
        then pure (Just fullPath)
        else findExistingDirectory parentDir matches paths
  | otherwise = findExistingDirectory parentDir matches paths

uniqueSiblingPath :: FilePath -> String -> IO FilePath
uniqueSiblingPath dataDir suffix = do
  (path, handle) <-
    openTempFile
      (takeDirectory dataDir)
      (takeFileName dataDir ++ suffix)
  hClose handle
  removeFile path
  pure path

restoreBackup :: (FilePath -> FilePath -> IO ()) -> FilePath -> FilePath -> IO ()
restoreBackup rename dataDir backupDir = do
  cacheExists <- doesPathExist dataDir
  backupExists <- doesPathExist backupDir
  when (backupExists && not cacheExists) (rename backupDir dataDir)

tryFileSystem :: IO a -> IO (Either UpdateError a)
tryFileSystem operation = do
  result <- try operation
  case result of
    Left (fileError :: IOException) ->
      pure (Left (FileSystemError (show fileError)))
    Right resultValue -> pure (Right resultValue)

trySynchronous :: IO a -> IO (Either SomeException a)
trySynchronous operation =
  (Right <$> operation) `catch` \exception ->
    case fromException exception :: Maybe SomeAsyncException of
      Just asyncException -> throwIO asyncException
      Nothing -> pure (Left exception)

classifyExtractionError :: SomeException -> UpdateError
classifyExtractionError exception =
  case fromException exception :: Maybe IOException of
    Just fileError -> FileSystemError (show fileError)
    Nothing -> ArchiveError (show exception)

ignoreFileSystem :: IO () -> IO ()
ignoreFileSystem operation = operation `catch` \(_ :: IOException) -> pure ()

renderUpdateError :: UpdateError -> String
renderUpdateError updateError =
  case updateError of
    DownloadError message -> "download failed: " ++ message
    HttpStatusError status -> "server returned HTTP status " ++ show status
    ArchiveError _ -> "downloaded archive is invalid"
    FileSystemError message -> "cache operation failed: " ++ message

computeLocale :: Maybe String -> Locale
computeLocale lang = case map toLower <$> lang of
                       Nothing -> Missing
                       Just ('e':'n':_) -> English
                       Just (a:b:'_':_) -> Other [a,b]
                       Just (a:b:c:'_':_) -> Other [a,b,c]
                       Just other -> Unknown other

getPagePath :: Locale -> String -> [String] -> IO (Maybe FilePath)
getPagePath locale page pDirs = do
  dataDir <- getXdgDirectory XdgData tldrDirName
  let currentLocale = case locale of
                        English -> "pages"
                        Other xs -> "pages." <> xs
                        Unknown xs -> "pages." <> xs
                        Missing -> "pages"
      pageDir = dataDir </> currentLocale
      paths = map (\x -> pageDir </> x </> page <.> "md") pDirs
  foldr1 (<|>) <$> mapM pageExists paths

pageExists :: FilePath -> IO (Maybe FilePath)
pageExists fname = do
  exists <- doesFileExist fname
  if exists
    then return $ Just fname
    else return Nothing


getCheckDirs :: ViewOptions -> [String]
getCheckDirs voptions =
  case platformOption voptions of
    Nothing -> checkDirs
    Just platform -> nubOrd $ ["common", platform] <> checkDirs

getNoColorEnv :: IO ColorSetting
getNoColorEnv = do
  noColorSet <- lookupEnv "NO_COLOR"
  return $ case noColorSet of
    Just _ -> NoColor
    Nothing -> UseColor

-- | Strip out duplicates
nubOrd :: Ord a => [a] -> [a]
nubOrd = loop mempty
  where
    loop _ [] = []
    loop !s (a:as)
      | a `Set.member` s = loop s as
      | otherwise = a : loop (Set.insert a s) as
