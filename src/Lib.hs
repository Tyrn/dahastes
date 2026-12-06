{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Support for Procrustes SmArT utility (audio album builder).
module Lib (
  cmpstrNaturally,
  humanFine,
  Settings (..),
  description,
  settingsP,
  copyAlbum,
  Ctx (..),
  App,
  makeCounter,
  initialCtx,
) where

import Control.Foldl qualified as FL
import Control.Monad.Catch (onException)
import Control.Monad.Extra
import Control.Monad.Reader
import Data.Char (toUpper)
import Data.Foldable (traverse_)
import Data.IORef
import Data.List (sortBy)
import Data.Maybe
import Data.Monoid
import Data.String.Interpolate (i)
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), diffUTCTime, getCurrentTime)
import Data.Version (showVersion)
import Initials
import PathUtils (isRelativeTo)
import Paths_dahastes (version)
import Sound.HTagLib
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, removeFile)
import System.FilePath (makeRelative, pathSeparator)
import System.IO hiding (stderr, stdout)
import System.IO.Error (catchIOError)
import System.IO.Temp (emptySystemTempFile)
import System.PosixCompat.Files qualified as Posix
import System.Process (callProcess)
import Text.Printf
import Text.Regex.TDFA
import TimeUtils (formatDuration)
import Turtle hiding (find, printf, sortBy, stderr, stdout)
import Prelude

{- ReaderT, which serves globally available objects; locally available, that is :) -}

data Ctx = Ctx
  { ctxSettings :: Settings
  , ctxCounter :: Counter
  , ctxFileCount :: Int
  , ctxByteCount :: Integer
  , ctxFileCountWidth :: Int
  , ctxDstRoot :: FilePath
  , ctxStart :: UTCTime
  }

-- | A starting context (makes deferred initialization possible).
initialCtx :: Settings -> Counter -> Ctx
initialCtx args counter =
  Ctx
    { ctxSettings = args
    , ctxCounter = counter
    , ctxFileCount = 0
    , ctxByteCount = 0
    , ctxFileCountWidth = 1
    , ctxDstRoot = ""
    , ctxStart = UTCTime (fromGregorian 1970 1 1) 0
    }

type App = ReaderT Ctx IO

asksSettings :: (Settings -> a) -> App a
asksSettings sOption = asks (sOption . ctxSettings)

{- Command line parser -}

-- | Represents command line options.
data Settings = Settings
  { sVerbose :: !Bool
  , sDropTracknumber :: !Bool
  , sStripDecorations :: !Bool
  , sFileTitle :: !Bool
  , sFileTitleNum :: !Bool
  , sSortLex :: !Bool
  , sTreeDst :: !Bool
  , sDropDst :: !Bool
  , sReverse :: !Bool
  , sOverwrite :: !Bool
  , sDryrun :: !Bool
  , sCount :: !Bool
  , sFileType :: !(Maybe Text)
  , sPrependSubdirName :: !Bool
  , sUnifiedName :: !(Maybe Text)
  , sAlbumNum :: !(Maybe Int)
  , sArtistTag :: !(Maybe Text)
  , sAlbumTag :: !(Maybe Text)
  , sSrc :: !FilePath
  , sDst :: !FilePath
  }

ar :: String
ar = "\x1f4a5" -- Danger

hi :: String
hi = "\x2728" -- Feature

_au :: String
_au = "\x1f98b" -- Aglais urticae

tw :: String
tw = "\x2b51" -- Small star

tk :: String
tk = "\x2713" -- Tick

su :: String
su = "❔" -- Doubt

-- | Command line options definition.
settingsP :: Parser Settings
settingsP =
  Settings
    <$> switch "verbose" 'v' [i|#{hi} Unless verbose, just progress bar is shown|]
    <*> switch "drop-tracknumber" 'd' "Do not set the track number tag"
    <*> switch "strip-decorations" 's' "Strip file and directory name decorations"
    <*> switch "file-title" 'f' "Use file name for title tag"
    <*> switch "file-title-num" 'F' "Use numbered file name for the title tag"
    <*> switch "sort-lex" 'x' "Sort files lexicographically"
    <*> switch "tree-dst" 't' "Retain the tree structure of the source album at destination"
    <*> switch "drop-dst" 'p' "Do not create destination directory"
    <*> switch "reverse" 'r' "Copy files in reverse order (number one file is the last to be copied)"
    <*> switch "overwrite" 'w' [i|#{ar} Silently remove existing destination directory|]
    <*> switch "dry-run" 'y' "Without writing; trumps -w, too"
    <*> switch "count" 'c' "Just count the files"
    <*> optional (optText "file-type" 'e' "Accept only audio files of the specified type")
    <*> switch "prepend-subdir-name" 'i' "Prepend current subdirectory name to a file name"
    <*> optional (optText "unified-name" 'u' [i|#{hi}#{hi} Base name for everything, except for the "Artist" tag|])
    <*> optional (optInt "album-num" 'b' "Add album number to destination")
    <*> optional (optText "artist" 'a' [i|#{hi}#{hi} "Artist" tag|])
    <*> optional (optText "album" 'm' [i|#{hi} "Album" tag|])
    <*> argPath "src" "Source directory"
    <*> argPath "dst" "Destination directory"

-- | Utility description (help screen header).
description :: Description
description =
  [i|  Dahastes a.k.a. Procrustes SmArT is a CLI utility for copying subtrees containing
  supported audio files in sequence, naturally sorted. The end result is a flattened copy
  of the source subtree. "Flattened" means that only a namesake of the root source
  directory is created, where all the files get copied to, names prefixed with a serial
  number. Tag "Track Number" is set, tags "Title", "Artist", and "Album" can be replaced
  optionally. The writing process is strictly sequential: either starting with the number
  one file, or in the reversed order. This can be important for some mobile devices.
  #{hi} Really useful options. #{su} Suspicious media.
  v#{showVersion version}

  Examples; SRC as a directory:

  robinson-crusoe $ dahastes -va 'Daniel "Goldeneye" Defoe' -m 'Robinson Crusoe' . /run/media/player

  SRC as a single file:

  library $ dahastes -vspa 'Vladimir Nabokov' -u Ada ada.ogg .|]

-- | Gets file size in bytes.
fsize :: FilePath -> IO Integer
fsize path = do
  status <- Posix.getFileStatus path
  pure $ fromIntegral $ Posix.fileSize status

-- On Windows, use System.Directory.getFileSize

{- | Counts audio files and sums their sizes recursively.
Returns (count, totalBytes).
-}
treeCount :: Settings -> IO (Int, Integer)
treeCount args = do
  src <- realpath (sSrc args)
  go src (0, 0)
 where
  go :: FilePath -> (Int, Integer) -> IO (Int, Integer)
  go dir acc = do
    names <- listDirectory dir
    foldM step acc names
   where
    step (cnt, total) name = do
      let child = dir </> name
      isDir <- doesDirectoryExist child
      if isDir
        then go child (cnt, total)
        else
          if isAudioFile args child
            then do
              size <- fsize child
              pure (cnt + 1, total + size)
            else pure (cnt, total)

-- Builds compare function according to options (for dirList only)
makeCompare :: Settings -> (FilePath -> FilePath -> Ordering)
makeCompare args =
  let path = dropExtension
      cmp =
        if sSortLex args
          then \xx y -> compare (path xx) (path y)
          else \xx y -> cmpstrNaturally (path xx) (path y)
   in if sReverse args
        then flip cmp
        else cmp

{- | Serves the list of directories and the list of audio files
of a given parent directory (immediate offspring).

If @src@ is itself a regular file, returns an empty directory list
and a singleton list containing that file, provided it is an audio
file; otherwise returns two empty lists.
-}
dirList :: FilePath -> App ([FilePath], [FilePath])
dirList src = do
  args <- asksSettings id
  isFile <- liftIO $ doesFileExist src
  if isFile
    then
      pure
        ( []
        , if isAudioFile args src then [src] else []
        )
    else do
      let cmp = makeCompare args
      list <- liftIO $ (ls src) `fold` FL.list
      (dirs, files) <- (liftIO . partitionM testdir) list
      pure
        ( sortBy cmp dirs
        , sortBy cmp $ filter (isAudioFile args) files
        )

-- | Makes a file name prefix or suffix out of the Artist Tag, if there is any.
artistGroomedToJoin :: Settings -> Bool -> String
artistGroomedToJoin args asPrefix
  | null name = name
  | asPrefix = name <> " - "
  | otherwise = " - " <> name -- asSuffix
 where
  name = maybe "" T.unpack (sArtistTag args)

{- | Copies `srcFile` to `dstFile`, emitting a delayed "still working" signal
that depends on `-v, --verbose`.

NB Delay not yet implemented.
-}
fcopy :: FilePath -> FilePath -> App ()
fcopy srcFile dstFile = do
  -- args <- asksSettings id

  -- let warn = if sVerbose args then "Wait...\n" else "⏳"
  -- liftIO $ putStr warn

  cp srcFile dstFile

  srcSize <- liftIO $ fsize srcFile
  dstSize <- liftIO $ fsize dstFile
  when (srcSize /= dstSize) $ exit (ExitFailure 29)

{- | Stage a tagged copy in the system temp directory, then copy that
to the destination as a single plain write. The destination is never
mutated after it appears.
-}
shipViaTemp :: FilePath -> FilePath -> Int -> App ()
shipViaTemp srcFile dstFile n = do
  tmp <- liftIO $ emptySystemTempFile "tagtmp"
  let cleanup = liftIO $ removeFile tmp `catchIOError` \_ -> pure ()
  cp srcFile tmp `onException` cleanup
  setTagsToCopy n tmp `onException` cleanup
  fcopy tmp dstFile `onException` cleanup
  cleanup

-- | Makes one copy from source to destination directory.
copyFile :: FilePath -> FilePath -> App ()
copyFile stepDown srcFile = do
  args <- asksSettings id
  counter <- asks ctxCounter
  next <- liftIO $ counter 1
  total <- asks ctxFileCount
  totw <- asks ctxFileCountWidth
  dstRoot <- asks ctxDstRoot

  let n = if sReverse args then total - next + 1 else next
      dst = shapeDst args dstRoot total totw n stepDown srcFile

  exists <- testfile dst
  if exists
    then
      liftIO $ printf "File \"%s\" already copied. Review your options.\n" dst
    else do
      unless (sDryrun args) $ shipViaTemp srcFile dst n
      putCopy n srcFile dst

-- | Makes destination file path.
shapeDst :: Settings -> FilePath -> Int -> Int -> Int -> FilePath -> FilePath -> FilePath
shapeDst args dstRoot total totw n dstStep srcFile =
  let prefx =
        if sStripDecorations args && (isNothing (sUnifiedName args) || total == 1)
          then ""
          else
            zeroPad n totw
              <> "-"
              <> if sPrependSubdirName args && length dstStep > 0
                then "[" <> concatMap (\c -> if c == pathSeparator then "][" else [c]) dstStep <> "]-"
                else ""
      name = case sUnifiedName args of
        Just uName -> T.unpack uName <> artistGroomedToJoin args False
        Nothing -> baseName srcFile
      ext = case extension srcFile of
        Just extn -> "." <> extn
        Nothing -> ""
   in dstRoot </> (if sTreeDst args then dstStep else "") </> (prefx <> name <> ext)

ordered :: (Applicative f) => Bool -> f () -> f () -> f ()
ordered swap a b
  | swap = b *> a
  | otherwise = a *> b

-- | Walks the source tree, recreates it at destination according to options.
traverseTheTree :: FilePath -> FilePath -> App ()
traverseTheTree srcDir stepDown = do
  args <- asksSettings id
  dstRoot <- asks ctxDstRoot
  (dirs, files) <- dirList srcDir

  let walk srcdir = do
        let step = stepDown </> filename srcdir
        when (sTreeDst args && not (sDryrun args)) $ mkdir (dstRoot </> step)
        traverseTheTree srcdir step

      walkDirs = traverse_ walk dirs
      copyFiles = traverse_ (copyFile stepDown) files

  ordered (sReverse args) walkDirs copyFiles

-- | Fires the files into the already existing destination directory.
traverseAlbum :: FilePath -> App ()
traverseAlbum srcDir = do
  putHeader
  traverseTheTree srcDir ""
  putFooter

-- | Copies the album.
copyAlbum :: App ()
copyAlbum = do
  args <- asksSettings id
  t0 <- liftIO $ getCurrentTime

  dst <- realpath (sDst args)

  unlessM (testdir dst) $ do
    liftIO $ printf "Destination directory \"%s\" does not exist\n" dst
    exit (ExitFailure 1)

  src <- realpath (sSrc args)

  let srcName = basename src -- Sometimes src can be a file: beware!
      albumNum = case sAlbumNum args of
        Just num -> zeroPad num 2 <> "-"
        Nothing -> ""
      baseDst = case sUnifiedName args of
        Just uname ->
          albumNum
            <> artistGroomedToJoin args True
            <> T.unpack uname
        Nothing -> albumNum <> srcName
      execDst = dst </> if sDropDst args then "" else baseDst

  isFileSrc <- liftIO $ doesFileExist src

  -- A very special case of a single file to copy.
  when (isFileSrc) $ do
    when (not $ isAudioFile args src) $ do
      liftIO $ printf "\"%s\" isn't an audio file\n" src
      exit (ExitFailure 1)

    size <- liftIO $ fsize src
    let
      -- Deferred Ctx initialization
      extendCtx ctx =
        ctx
          { ctxFileCount = 1
          , ctxByteCount = size
          , ctxFileCountWidth = 1
          , ctxDstRoot = execDst
          , ctxStart = t0
          }
    local extendCtx $ doAlbum src
    exit ExitSuccess

  unlessM (testdir src) $ do
    liftIO $ printf "Source directory \"%s\" does not exist\n" src
    exit (ExitFailure 1)

  (fileCount, byteCount) <- liftIO $ treeCount args
  let fileCountWidth = length $ show fileCount

  when (fileCount < 1) $ do
    liftIO $ printf "No audio files discovered in the source directory\n"
    exit ExitSuccess

  when (sCount args) $ do
    liftIO $ printf "Files: %d; Volume: %s\n" fileCount (humanFine byteCount)
    exit ExitSuccess

  when (dst `isRelativeTo` src) $ do
    liftIO $ printf "Target directory \"%s\"\n" dst
    liftIO $ printf "is inside source \"%s\"\n" src
    exit (ExitFailure 1)

  let
    -- Deferred Ctx initialization
    extendCtx ctx =
      ctx
        { ctxFileCount = fileCount
        , ctxByteCount = byteCount
        , ctxFileCountWidth = fileCountWidth
        , ctxDstRoot = execDst
        , ctxStart = t0
        }
  local extendCtx $ doAlbum src
 where
  doAlbum :: FilePath -> App ()
  doAlbum src = do
    args <- asksSettings id
    execDst <- asks ctxDstRoot

    if sDropDst args
      then traverseAlbum src
      else do
        exists <- testdir execDst
        if exists
          then
            if sOverwrite args
              then do
                unless (sDryrun args) $ do
                  rmtree execDst
                  mkdir execDst
                traverseAlbum src
              else
                liftIO $ printf "Destination directory \"%s\" already exists\n" execDst
          else do
            unless (sDryrun args) $ mkdir execDst
            traverseAlbum src

{- Counter, mostly global -}

-- | Represents a nonlocal counter.
type Counter = Int -> IO Int

-- | Returns a function capable of returning increasing values (counter).
makeCounter :: IO Counter
makeCounter = do
  r <- newIORef 0
  pure
    ( \idx -> do
        modifyIORef r (+ idx)
        readIORef r
    )

{- Audio tags management -}

-- | Makes custom title tag
shapeTitle :: Settings -> Int -> String -> String -> Text
shapeTitle args n fileName ss =
  T.pack
    ( if sFileTitleNum args
        then printf "%d>%s" n fileName -- Add Track Number to Title
        else
          if sFileTitle args
            then fileName
            else printf "%d %s" n ss
    )

setTagsToCopy :: Int -> FilePath -> App ()
setTagsToCopy trackNum file = do
  args <- asksSettings id
  liftIO $ setTagsToCopy' args trackNum file

-- | Sets tags to the destination file.
setTagsToCopy' :: Settings -> Int -> FilePath -> IO ()
setTagsToCopy' args trackNum file
  | isJust (sArtistTag args) && isAlbumTag =
      st $
        titleSetter
          ( mkTitle $
              tt
                ( T.unpack $
                    initials artist
                      <> " - "
                      <> album
                )
          )
          <> artistSetter (mkArtist artist)
          <> albumSetter (mkAlbum album)
          <> track
  | isJust (sArtistTag args) =
      st $
        titleSetter (mkTitle $ tt $ T.unpack artist)
          <> artistSetter (mkArtist artist)
          <> track
  | isAlbumTag =
      st $
        titleSetter (mkTitle $ tt $ T.unpack album)
          <> albumSetter (mkAlbum album)
          <> track
  | otherwise = pure ()
 where
  st = setTags file Nothing
  tt = shapeTitle args trackNum (baseName file)
  artist = fromMaybe "*" (sArtistTag args)
  album = case sUnifiedName args of
    Just uname -> uname
    Nothing -> fromMaybe "*" (sAlbumTag args)
  isAlbumTag = isJust (sAlbumTag args) || isJust (sUnifiedName args)
  track =
    if sDropTracknumber args
      then mempty
      else trackNumberSetter (mkTrackNumber trackNum)

{- FilePath helpers -}

-- | Returns base name plain or dotted
baseName :: FilePath -> FilePath
baseName = dropExtension . filename

{- String utilities -}

-- | Returns True in case of audio file extension.
isAudioFile :: Settings -> FilePath -> Bool
isAudioFile args file =
  let ext = case extension file of
        Just extn -> fmap toUpper extn
        Nothing -> ""
   in elem ext checkList
 where
  checkList = case sFileType args of
    Just ftype -> [dropWhile (== '.') (T.unpack $ T.toUpper ftype)]
    Nothing -> ["MP3", "M4A", "M4B", "OGG", "WMA", "FLAC", "OPUS", "APE", "WAV"]

{- | Returns a zero-padded numeric literal.

Examples:

>>> zeroPad 3 5
"00003"
>>> zeroPad 15331 3
"15331"
-}
zeroPad :: Int -> Int -> String
zeroPad n len = printf ("%0" <> printf "%d" len <> "d") n

{- | Returns a list of integer numbers embedded in a string arguments.

Examples:

>>> strStripNumbers "ab11cdd2k.144"
[11,2,144]
>>> strStripNumbers "Ignacio Vazquez-Abrams"
[]
-}
strStripNumbers :: String -> [Int]
strStripNumbers str =
  let numbers = concat (str =~ ("[0-9]+" :: String) :: [[String]])
   in [read n :: Int | n <- numbers]

{- | If both strings contain digits, returns numerical comparison based on the numeric
values embedded in the strings, otherwise returns the standard string comparison.
The idea of the natural sort as opposed to the standard lexicographic sort is one of coping
with the possible absence of the leading zeros in 'numbers' of files or directories.

Examples:

>>> cmpstrNaturally "" ""
EQ
>>> cmpstrNaturally "2a" "10a"
LT
>>> cmpstrNaturally "alfa" "bravo"
LT
>>> cmpstrNaturally "2charlie" "charlie"
GT
-}
cmpstrNaturally :: String -> String -> Ordering
cmpstrNaturally xx yy =
  let nx = strStripNumbers xx
      ny = strStripNumbers yy
   in case (null nx, null ny) of
        (False, False) -> compare nx ny
        (True, True) -> compare xx yy
        (True, False) -> LT
        _ -> GT

{- Console output -}

{- | Human-readable byte count, nicely rounded.

>>> humanFine 42
"42"
>>> humanFine 1800
"2kB"
>>> humanFine 123456789
"117.7MB"
-}
humanFine :: Integer -> String
humanFine bytes
  | bytes > 1 =
      let trueExp = integerLogBase 1024 bytes
          unitIdx = min trueExp (length unitList - 1)
          quotient = fromIntegral bytes / (1024 ^ unitIdx :: Double)
          (unitName, numDecimals, _, _) = unitList !! unitIdx
       in printf ("%." ++ show numDecimals ++ "f%s") quotient unitName
  | bytes == 0 = "0"
  | bytes == 1 = "1"
  | otherwise = "humanFine error; bytes: " ++ show bytes
 where
  unitList :: [(String, Int, Text, Text)]
  unitList =
    [ ("", 0, "1024^0", "Byte")
    , ("kB", 0, "1024^1", "Kilobyte")
    , ("MB", 1, "1024^2", "Megabyte")
    , ("GB", 2, "1024^3", "Gigabyte")
    , ("TB", 2, "1024^4", "Terabyte")
    , ("PB", 2, "1024^5", "Petabyte")
    , ("EB", 2, "1024^6", "Exabyte")
    , ("ZB", 2, "1024^7", "Zettabyte")
    , ("YB", 2, "1024^8", "Yottabyte")
    ]

  integerLogBase :: Integer -> Integer -> Int
  integerLogBase b n
    | n < b = 0
    | otherwise = 1 + integerLogBase b (n `div` b)

-- | Root directory image, with a smart arrowhead.
rdImage :: Bool -> App (String)
rdImage isOnTop = do
  totw <- asks ctxFileCountWidth
  rootDir <- asks ctxDstRoot
  let arrowHead = replicate (totw * 2 + 1) '>'
      sep = [pathSeparator]
      rd = rootDir <> sep
      top = [rd, "  ", arrowHead]
      dst = if isOnTop then concat top else (concat . reverse) top
  pure dst

-- | Prints the header of the output to the console.
putHeader :: App ()
putHeader = do
  args <- asksSettings id
  rd <- rdImage True

  if sVerbose args || sDryrun args
    then liftIO $ putStr (rd <> "\n\n")
    else liftIO $ putStr (rd <> "\n" <> "Start ")

-- | Prints a single file copy info to the console.
putCopy :: Int -> FilePath -> FilePath -> App ()
putCopy n srcFile dstFile = do
  args <- asksSettings id
  total <- asks ctxFileCount
  totw <- asks ctxFileCountWidth
  dstRoot <- asks ctxDstRoot

  let dst = makeRelative dstRoot dstFile

  if sVerbose args || sDryrun args
    then do
      size <- liftIO $ fsize srcFile
      let fmt =
            "%"
              <> printf "%d" totw
              <> [i|d#{if sDryrun args then tw else tw}%d  %s|]
              <> (if sDryrun args then [i| #{tk} #{humanFine size}|] else "")
              <> "\n"
       in liftIO $ putStr (printf fmt n total dst)
    else liftIO $ putStr "."

-- | Prints the footer of the output to the console.
putFooter :: App ()
putFooter = do
  args <- asksSettings id
  total <- asks ctxFileCount
  byteCount <- asks ctxByteCount
  t0 <- asks ctxStart
  t1 <- liftIO $ getCurrentTime
  rd <- rdImage False

  let bcount = humanFine byteCount
      dur = formatDuration $ diffUTCTime t1 t0

  if sVerbose args || sDryrun args
    then
      if sDryrun args
        then liftIO $ putStr (printf "\n%s\n\nTotal of %d file(s) good to copy; Volume: %s\n" rd total bcount)
        else liftIO $ putStr (printf "\n%s\n\nTotal of %d file(s) copied; Volume: %s (%s)\n" rd total bcount dur)
    else liftIO $ putStr (printf " Done(%d); Volume: %s (%s)\n%s\n" total bcount dur rd)

{- Below are just musings on adb and laziness, not used for the time being -}

_adbPush :: FilePath -> FilePath -> App ()
_adbPush src dst = do
  liftIO $ callProcess "adb" ["push", src, dst]

_adbMkdir :: FilePath -> App ()
_adbMkdir path = do
  liftIO $ callProcess "adb" ["shell", "mkdir", "-p", path]

-- | Serves the list of all audio files in the source directory.
_treeList :: Settings -> IO [FilePath]
_treeList args = do
  list <- (lstree $ sSrc args) `fold` FL.list
  pure $ filter (isAudioFile args) list

_treeListLazy :: Settings -> Shell FilePath
_treeListLazy args =
  mfilter (isAudioFile args) (lstree (sSrc args))

__treeList :: Settings -> IO [FilePath]
__treeList args = _treeListLazy args `fold` FL.list

-- | This is the monadic cousin of mfilter. In Shell, mzero drops the element.
mfilterM :: (MonadPlus m) => (a -> m Bool) -> m a -> m a
mfilterM p ma = do
  a <- ma
  ok <- p a
  if ok then pure a else mzero

-- The introduction of sorting will kill laziness, of course.
__dirListLazy :: FilePath -> App (Shell FilePath, Shell FilePath)
__dirListLazy src = do
  args <- asksSettings id
  let dirs = mfilterM testdir (ls src)
      files = mfilter (isAudioFile args) (ls src)
  pure (dirs, files)

data DirEntry = IsDir FilePath | IsFile FilePath

_dirListLazy :: FilePath -> App (Shell DirEntry)
_dirListLazy src = do
  args <- asksSettings id
  let entries = (ls src) >>= classify args
  pure entries
 where
  classify :: Settings -> FilePath -> Shell DirEntry
  classify args p = do
    ok <- liftIO $ testdir p
    if ok
      then pure (IsDir p)
      else
        if isAudioFile args p
          then pure (IsFile p)
          else mzero
