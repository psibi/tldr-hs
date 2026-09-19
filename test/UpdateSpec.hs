module UpdateSpec (tests) where

import Codec.Archive.Zip
import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, throwIO)
import Control.Monad (forM_)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.List (isInfixOf)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , doesDirectoryExist
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  , renameDirectory
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Tasty
import Test.Tasty.HUnit
import Tldr.App.Handler
  ( UpdateError(..)
  , renderUpdateError
  , updateTldrPagesFrom
  , promoteCacheWith
  )

tests :: TestTree
tests =
  testGroup
    "cache update tests"
    [ testCase "valid archive replaces the cache" testValidArchive
    , testCase "HTML response is reported as an archive error" testHtmlResponse
    , testCase "HTTP errors are rejected before archive parsing" testHttpErrors
    , testCase "failed update preserves an existing cache" testExistingCacheSurvives
    , testCase "truncated ZIP is reported as an archive error" testTruncatedArchive
    , testCase "incomplete ZIP does not replace the cache" testIncompleteArchive
    , testCase "extraction failure preserves an existing cache" testExtractionFailure
    , testCase "stranded backup is restored before downloading" testBackupRecovery
    , testCase "unrelated old directories are never recovered" testUnrelatedBackup
    , testCase "invalid UTF-8 filenames are controlled errors" testInvalidFilename
    , testCase "promotion failure restores the previous cache" testPromotionFailure
    , testCase "rollback failure retains a recoverable backup" testRollbackFailure
    , testCase "overlapping updates leave a complete cache" testConcurrentUpdates
    , testCase "racing promotions preserve the winning cache" testRacingPromotions
    , testCase "HTTP and archive failures preserve the cache" testFailedResponses
    ]

testValidArchive :: Assertion
testValidArchive = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
      page = cacheDir </> "pages" </> "common" </> "example.md"
      oldPage = cacheDir </> "pages" </> "common" </> "old.md"
  _ <- seedOldCache cacheDir
  result <- updateTldrPagesFrom cacheDir (response 200 validArchive)
  result @?= Right ()
  pageExists <- doesFileExist page
  assertBool "the page was extracted into the live cache" pageExists
  BL8.readFile page >>= (@?= pageContents)
  oldPageExists <- doesFileExist oldPage
  assertBool "the previous cache was removed after promotion" (not oldPageExists)

testHtmlResponse :: Assertion
testHtmlResponse = withTestDirectory $ \root -> do
  result <- updateTldrPagesFrom (root </> "cache") (response 200 htmlBody)
  assertArchiveError result
  assertBool
    "the user-facing error does not expose Data.Binary.Get"
    (not ("Data.Binary.Get" `isInfixOf` either renderUpdateError (const "") result))

testHttpErrors :: Assertion
testHttpErrors = withTestDirectory $ \root ->
  forM_ [404, 500] $ \status -> do
    result <- updateTldrPagesFrom (root </> show status) (response status validArchive)
    result @?= Left (HttpStatusError status)

testExistingCacheSurvives :: Assertion
testExistingCacheSurvives = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
  oldPage <- seedOldCache cacheDir
  result <-
    updateTldrPagesFrom cacheDir (pure (Left (DownloadError "network unavailable")))
  result @?= Left (DownloadError "network unavailable")
  BL8.readFile oldPage >>= (@?= oldPageContents)

testTruncatedArchive :: Assertion
testTruncatedArchive = withTestDirectory $ \root -> do
  let truncatedZip = BL.pack [0x50, 0x4b, 0x03, 0x04, 0x14, 0x00]
  result <- updateTldrPagesFrom (root </> "cache") (response 200 truncatedZip)
  assertArchiveError result

testIncompleteArchive :: Assertion
testIncompleteArchive = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
  oldPage <- seedOldCache cacheDir
  result <- updateTldrPagesFrom cacheDir (response 200 incompleteArchive)
  assertArchiveError result
  BL8.readFile oldPage >>= (@?= oldPageContents)

testExtractionFailure :: Assertion
testExtractionFailure = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
  oldPage <- seedOldCache cacheDir
  result <- updateTldrPagesFrom cacheDir (response 200 badCrcArchive)
  assertArchiveError result
  BL8.readFile oldPage >>= (@?= oldPageContents)

testBackupRecovery :: Assertion
testBackupRecovery = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
      recoveredPage = cacheDir </> "pages" </> "common" </> "old.md"
  let backupRoot = cacheDir ++ "123.old"
  _ <- seedOldCache (backupRoot </> "cache")
  writeFile (backupRoot </> ".tldr-hs-backup-v1") "tldr-hs cache transaction\n"
  result <-
    updateTldrPagesFrom cacheDir (pure (Left (DownloadError "network unavailable")))
  result @?= Left (DownloadError "network unavailable")
  BL8.readFile recoveredPage >>= (@?= oldPageContents)

testUnrelatedBackup :: Assertion
testUnrelatedBackup = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
      unrelatedDir = root </> "cache-notes.old"
  unrelatedPage <- seedOldCache unrelatedDir
  result <- updateTldrPagesFrom cacheDir (response 200 validArchive)
  result @?= Right ()
  BL8.readFile unrelatedPage >>= (@?= oldPageContents)

testInvalidFilename :: Assertion
testInvalidFilename = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
      -- Replace the ASCII filename marker in both ZIP headers with invalid
      -- UTF-8. The body is empty, so no compressed payload needs modification.
      archive = addEntryToArchive (toEntry "~.md" 0 BL.empty) (archiveWith commonEntry)
      corrupt = BL.map (\byte -> if byte == 126 then 255 else byte) (fromArchive archive)
  oldPage <- seedOldCache cacheDir
  result <- updateTldrPagesFrom cacheDir (response 200 corrupt)
  assertArchiveError result
  BL8.readFile oldPage >>= (@?= oldPageContents)

testPromotionFailure :: Assertion
testPromotionFailure = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
      stagingDir = root </> "staging"
      rename source destination
        | source == stagingDir = ioError (userError "injected promotion failure")
        | otherwise = renameDirectory source destination
  oldPage <- seedOldCache cacheDir
  _ <- seedOldCache stagingDir
  result <- promoteCacheWith rename cacheDir stagingDir
  assertFileSystemError result
  BL8.readFile oldPage >>= (@?= oldPageContents)
  doesDirectoryExist stagingDir >>= assertBool "failed staging was cleaned up" . not

testRollbackFailure :: Assertion
testRollbackFailure = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
      stagingDir = root </> "staging"
      rename source destination
        | source == cacheDir = renameDirectory source destination
        | otherwise = ioError (userError "injected promotion and rollback failure")
  _ <- seedOldCache cacheDir
  _ <- seedOldCache stagingDir
  result <- promoteCacheWith rename cacheDir stagingDir
  assertFileSystemError result
  -- Recovery must find the name generated by production, not a hand-written
  -- approximation of openTempFile's naming convention.
  recovered <- updateTldrPagesFrom cacheDir (pure (Left (DownloadError "offline")))
  recovered @?= Left (DownloadError "offline")
  BL8.readFile (cacheDir </> "pages" </> "common" </> "old.md") >>= (@?= oldPageContents)

testConcurrentUpdates :: Assertion
testConcurrentUpdates = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
  _ <- seedOldCache cacheDir
  ready <- newEmptyMVar
  release <- newEmptyMVar
  finished <- newEmptyMVar
  let delayedDownload = do
        putMVar ready ()
        takeMVar release
        response 200 validArchive
  _ <- forkFinally (updateTldrPagesFrom cacheDir delayedDownload) (putMVar finished)
  takeMVar ready
  result <- updateTldrPagesFrom cacheDir (response 200 validArchive)
  putMVar release ()
  other <- takeMVar finished >>= either throwIO pure
  result @?= Right ()
  other @?= Right ()
  forM_ ["common", "linux", "osx", "windows", "sunos"] $ \platform ->
    BL8.readFile (cacheDir </> "pages" </> platform </> "example.md") >>= (@?= pageContents)
  listDirectory root >>= (@?= ["cache"])

testFailedResponses :: Assertion
testFailedResponses = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
  oldPage <- seedOldCache cacheDir
  forM_ [(404, validArchive), (500, htmlBody), (200, htmlBody), (200, BL.take 6 validArchive)] $ \(status, body) -> do
    result <- updateTldrPagesFrom cacheDir (response status body)
    case result of
      Left _ -> pure ()
      Right () -> assertFailure "bad response unexpectedly installed"
    BL8.readFile oldPage >>= (@?= oldPageContents)

testRacingPromotions :: Assertion
testRacingPromotions = withTestDirectory $ \root -> do
  let cacheDir = root </> "cache"
      firstStage = root </> "first"
      secondStage = root </> "second"
  _ <- seedOldCache cacheDir
  _ <- seedOldCache firstStage
  winningPage <- seedOldCache secondStage
  BL8.writeFile winningPage (BL8.pack "winning cache")
  moved <- newEmptyMVar
  resume <- newEmptyMVar
  finished <- newEmptyMVar
  let pausedRename source destination = do
        renameDirectory source destination
        if source == cacheDir
          then putMVar moved () >> takeMVar resume
          else pure ()
  _ <- forkFinally (promoteCacheWith pausedRename cacheDir firstStage) (putMVar finished)
  takeMVar moved
  winner <- promoteCacheWith renameDirectory cacheDir secondStage
  putMVar resume ()
  loser <- takeMVar finished >>= either throwIO pure
  winner @?= Right ()
  assertFileSystemError loser
  BL8.readFile (cacheDir </> "pages" </> "common" </> "old.md") >>= (@?= BL8.pack "winning cache")

assertFileSystemError :: Either UpdateError () -> Assertion
assertFileSystemError (Left (FileSystemError _)) = pure ()
assertFileSystemError result = assertFailure ("expected a filesystem error, got " ++ show result)

response :: Int -> BL.ByteString -> IO (Either UpdateError (Int, BL.ByteString))
response status body = pure (Right (status, body))

validArchive :: BL.ByteString
validArchive = fromArchive (archiveWith commonEntry)

badCrcArchive :: BL.ByteString
badCrcArchive = fromArchive (archiveWith (commonEntry {eCRC32 = 0}))

incompleteArchive :: BL.ByteString
incompleteArchive =
  fromArchive (addEntryToArchive commonEntry emptyArchive)

archiveWith :: Entry -> Archive
archiveWith entry =
  foldr
    addEntryToArchive
    (addEntryToArchive entry emptyArchive)
    (map pageEntry ["linux", "osx", "windows", "sunos"])

commonEntry :: Entry
commonEntry = toEntry "pages/common/example.md" 0 pageContents

pageEntry :: FilePath -> Entry
pageEntry platform =
  toEntry ("pages" </> platform </> "example.md") 0 pageContents

pageContents :: BL.ByteString
pageContents = BL8.pack "# example\n"

htmlBody :: BL.ByteString
htmlBody = BL8.pack "<html><body>Not a zip archive</body></html>"

oldPageContents :: BL.ByteString
oldPageContents = BL8.pack "old cache\n"

seedOldCache :: FilePath -> IO FilePath
seedOldCache cacheDir = do
  let oldPage = cacheDir </> "pages" </> "common" </> "old.md"
  createDirectoryIfMissing True (cacheDir </> "pages" </> "common")
  BL8.writeFile oldPage oldPageContents
  pure oldPage

assertArchiveError :: Either UpdateError () -> Assertion
assertArchiveError result =
  case result of
    Left (ArchiveError _) -> pure ()
    _ -> assertFailure ("expected an archive error, got " ++ show result)

withTestDirectory :: (FilePath -> IO a) -> IO a
withTestDirectory = bracket createTestDirectory removePathForcibly

createTestDirectory :: IO FilePath
createTestDirectory = do
  tempDir <- getTemporaryDirectory
  (path, handle) <- openTempFile tempDir "tldr-hs-test"
  hClose handle
  removeFile path
  createDirectory path
  pure path
