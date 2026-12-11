-- |
-- This module provides a pager or cat utility.
-- The text is broken into pages based on the terminal size.
-- Forward and backward scrolling are supported.

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE RecordWildCards #-}


module HCat where

import System.IO
import System.Info
import qualified System.Process as Process
import qualified System.Environment as Env
import qualified System.IO.Error as IOError
import qualified System.Exit as Exit
import Data.Version (showVersion)
import qualified Paths_hcat
import qualified Data.ByteString as BS
import qualified Data.Char as Char
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Control.Exception as Exception
import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Monad (unless)
import qualified System.Posix.Signals.Exts as Signals
import qualified Data.Time.Clock as Clock
import qualified Data.Time.Format as TimeFormat
import qualified System.Directory as Directory
import qualified Text.Printf as Printf


-- |
-- File represents a text, its pages rendered for the current terminal size
-- and its current page counter.
-- The source is kept so the pages can be rendered again when the terminal is resized.
data File = File {
    currentPage :: Int,
    text        :: [Text.Text],
    fileSource  :: FileSource,
    renderedFor :: ScreenDimensions   -- ^ screen size the pages were rendered for
} deriving Show


-- |
-- The unrendered text of a File and the information for its status line.
data FileSource = FileSource {
    sourceInfo :: FileInfo,
    sourceText :: Text.Text
} deriving Show


-- |
-- Create a File showing its first page, rendered for the given screen size.
mkFile :: ScreenDimensions -> FileInfo -> Text.Text -> File
mkFile dims finfo contents =
    File 0 (paginate dims finfo contents) (FileSource finfo contents) dims


-- |
-- Render the pages of a File again for a new screen size.
-- The new current page is the one containing the source line
-- that was at the top of the old current page, so the view keeps its place.
repaginate :: ScreenDimensions -> File -> File
repaginate newDims f =
    f { currentPage = newPage, text = newPages, renderedFor = newDims }
    where
        FileSource finfo contents = fileSource f
        oldDims = renderedFor f
        newPages = paginate newDims finfo contents
        sourceLines = Text.lines contents
        -- number of screen rows each source line takes after wrapping
        rowCounts dims = map (length . wrapLine (screenColumns dims)) sourceLines
        oldTopRow = currentPage f * pageRows oldDims
        -- source line containing the old top row: count the lines ending at or before it
        topLine = length $ takeWhile (<= oldTopRow) $ scanl1 (+) (rowCounts oldDims)
        newTopRow = sum $ take topLine (rowCounts newDims)
        newPage = min (length newPages - 1) (newTopRow `div` pageRows newDims)


-- |
-- A stack of files; the top-level file is the one shown.
-- The stack is never empty: dropping the last file yields Nothing.
newtype FileStack = FileStack (NonEmpty File)
    deriving Show


-- |
-- Render all files on the stack again for a new screen size.
resizeStack :: ScreenDimensions -> FileStack -> FileStack
resizeStack dims (FileStack files) = FileStack (fmap (repaginate dims) files)


-- |
-- Get the stack without constructor.
getFileStack :: FileStack -> NonEmpty File
getFileStack (FileStack st) = st


-- |
-- Create a stack holding a single file.
singletonStack :: File -> FileStack
singletonStack f = FileStack (f :| [])


-- |
-- Get the top-level file.
topFile :: FileStack -> File
topFile = NonEmpty.head . getFileStack


-- |
-- Apply a function to the top-level file.
modifyTop :: (File -> File) -> FileStack -> FileStack
modifyTop g (FileStack (f :| rest)) = FileStack (g f :| rest)


-- |
-- Increment page counter of given File.
-- If page is already on the last page just leave it.
incCurrentPage :: File -> File
incCurrentPage f
    | currentPage f == length (text f) - 1 = f
    | otherwise = f { currentPage = currentPage f + 1 }


-- |
-- Decrement page counter of given File.
-- If page counter is zero just leave it.
decCurrentPage :: File -> File
decCurrentPage f
    | currentPage f == 0 = f
    | otherwise = f { currentPage = currentPage f - 1 }


-- |
-- Increment page number of top-level record.
incPage :: FileStack -> FileStack
incPage = modifyTop incCurrentPage


-- |
-- Decrement page number of top-level record.
decPage :: FileStack -> FileStack
decPage = modifyTop decCurrentPage


-- |
-- Get the current page number of the top-level record.
getPageNumber :: FileStack -> Int
getPageNumber = currentPage . topFile


-- |
-- Get the text of the top-level record.
getText :: FileStack -> [Text.Text]
getText = text . topFile


-- |
-- Return the number of Files on FileStack.
stackSize :: FileStack -> Int
stackSize = NonEmpty.length . getFileStack


-- |
-- Put a new File on top of FileStack.
addFile :: File -> FileStack -> FileStack
addFile f (FileStack files) = FileStack (NonEmpty.cons f files)


-- |
-- Drop top-level file from file stack.
-- Returns Nothing if it was the last file.
dropFile :: FileStack -> Maybe FileStack
dropFile (FileStack (_ :| rest)) = FileStack <$> NonEmpty.nonEmpty rest


-- |
-- The top-level function.
runHCat :: IO ()
runHCat = do
    args <- Env.getArgs
    case parseArgs args of
        Left err -> do
            hPutStrLn stderr ("hcat: " ++ err)
            hPutStrLn stderr "Try 'hcat --help' for more information."
            Exit.exitWith (Exit.ExitFailure 2)
        Right ShowHelp -> putStr helpText
        Right ShowVersion -> putStrLn versionText
        Right (ViewFile targetFilePath) -> viewFile targetFilePath


-- |
-- Show a file in the pager.
-- If the file cannot be read, print a short error and exit with code 1.
viewFile :: FilePath -> IO ()
viewFile targetFilePath = do
    isDirectory <- Directory.doesDirectoryExist targetFilePath
    if isDirectory
        then failWith "is a directory"
        else loadAndShow
    where
      failWith reason = do
          hPutStrLn stderr ("hcat: " ++ targetFilePath ++ ": " ++ reason)
          Exit.exitWith (Exit.ExitFailure 1)
      loadAndShow = do
        loaded <- Exception.try $ do
            contents <- decodeText <$> BS.readFile targetFilePath
            finfo <- fileInfo targetFilePath
            return (contents, finfo)
        case loaded of
            Left err -> failWith (describeIOError err)
            Right (contents, finfo) -> showFile contents finfo


-- |
-- A short description of why a file could not be read.
describeIOError :: Exception.IOException -> String
describeIOError err
    | IOError.isDoesNotExistError err = "no such file"
    | IOError.isPermissionError err = "permission denied"
    | otherwise = IOError.ioeGetErrorString err


-- |
-- Run the pager on the contents of a file.
showFile :: Text.Text -> FileInfo -> IO ()
showFile contents finfo = do
    termSize <- getTerminalSize
    hSetBuffering stdout NoBuffering
    withRawInput $ do
        events <- newChan
        withResizeEvents events $ withKeyReader events $
            showPages events (singletonStack (mkFile termSize finfo contents))


-- |
-- Events handled by the pager loop.
data Event
    = KeyEvent ContinueCancel           -- ^ a key mapped to a command
    | ResizeEvent                       -- ^ the terminal was resized
    | InputFailed Exception.IOException  -- ^ reading the keyboard failed


-- |
-- Read keys in a separate thread while the action runs and send them as events,
-- so the pager loop can react to resize events while waiting for a key.
-- The thread ends after Quit or when reading fails, and is stopped when the action ends:
-- while it waits for a key it holds the lock on stdin, which 'withRawInput' needs
-- to restore the terminal settings.
withKeyReader :: Chan Event -> IO a -> IO a
withKeyReader events action =
    Exception.bracket (forkIO loop) killThread (const action)
    where
        loop = do
            result <- Exception.try getContinue
            case result of
                Left err -> writeChan events (InputFailed err)
                Right cmd -> do
                    writeChan events (KeyEvent cmd)
                    unless (cmd == Quit) loop


-- |
-- Send a ResizeEvent whenever the terminal is resized (SIGWINCH)
-- while the action runs; the previous signal handler is restored afterwards.
withResizeEvents :: Chan Event -> IO a -> IO a
withResizeEvents events action =
    Exception.bracket
        (Signals.installHandler Signals.windowChange
            (Signals.Catch (writeChan events ResizeEvent)) Nothing)
        (\oldHandler -> Signals.installHandler Signals.windowChange oldHandler Nothing)
        (const action)


-- |
-- Decode the contents of a file as UTF-8.
-- Invalid byte sequences are replaced by U+FFFD instead of raising an error,
-- so files in other encodings can still be viewed.
decodeText :: BS.ByteString -> Text.Text
decodeText = TextEncoding.decodeUtf8With TextEncodingError.lenientDecode


-- |
-- Run an action with unbuffered input and echo switched off,
-- and restore the previous terminal settings afterwards,
-- even if the action ends with an exception (e.g. Ctrl-C or end of input).
withRawInput :: IO a -> IO a
withRawInput action = do
    oldBuffering <- hGetBuffering stdin
    oldEcho <- hGetEcho stdin
    Exception.bracket_
        (hSetBuffering stdin NoBuffering >> hSetEcho stdin False)
        (hSetBuffering stdin oldBuffering >> hSetEcho stdin oldEcho)
        action


-- |
-- What hcat was asked to do on the command line.
data Command
    = ShowHelp            -- ^ print the help and exit
    | ShowVersion         -- ^ print the version and exit
    | ViewFile FilePath   -- ^ show the file in the pager
    deriving (Eq, Show)


-- |
-- Parse the command line arguments.
-- Help and version options win over everything else before "--";
-- "--" ends the options, so a file name starting with "-" can follow it.
-- Returns an error message for invalid arguments.
parseArgs :: [String] -> Either String Command
parseArgs args
    | any (`elem` ["-h", "--help"]) options = Right ShowHelp
    | any (`elem` ["-V", "--version"]) options = Right ShowVersion
    | otherwise =
        case args of
            [] -> Left "no file given"
            ["--", path] -> Right (ViewFile path)
            [arg] | isOption arg -> Left ("unknown option: " ++ arg)
            [path] -> Right (ViewFile path)
            _ -> Left "too many arguments; hcat shows one file at a time"
    where
        options = takeWhile (/= "--") args
        isOption arg = "-" `List.isPrefixOf` arg && arg /= "-"


-- |
-- The usage line, shown by --help and on the help screen.
usageText :: String
usageText = "usage: hcat [options] <filepath>\n"


-- |
-- The keys of the pager, shown by --help and on the help screen.
keysText :: String
keysText = unlines
    [ "Keys:"
    , "  space, n   next page"
    , "  p          previous page"
    , "  h          show this help"
    , "  q          close the current screen (help or file)"
    , "  Ctrl-D     quit hcat"
    ]


-- |
-- The output of --help.
helpText :: String
helpText = unlines
    [ usageText
    , "Show a text file one screen at a time."
    , ""
    , "Options:"
    , "  -h, --help      show this help and exit"
    , "  -V, --version   show the version and exit"
    , "  --              end of options; the next argument is the file"
    , ""
    ] ++ keysText


-- |
-- The output of --version, taken from the package version.
versionText :: String
versionText = "hcat " ++ showVersion Paths_hcat.version


-- |
-- The commands supported by the pager.
-- Cancel closes the current file, Quit ends the pager.
data ContinueCancel = Help | Previous | Continue | Cancel | Quit deriving (Eq, Show)


-- | Clear terminal.
clearScreen :: IO ()
clearScreen = BS.putStr "\^[[1J\^[[1;1H"


-- |
-- Switch video to reverse mode.
reverseVideo :: String
reverseVideo = "\^[[7m"


-- |
-- Reset video to normal mode.
resetVideo :: String
resetVideo = "\^[[0m"


-- |
-- Get keys and map to commands.
-- Expects stdin to be unbuffered and without echo, see 'withRawInput'.
-- At the end of the input the pager quits.
getContinue :: IO ContinueCancel
getContinue = do
    eof <- hIsEOF stdin
    if eof then return Quit else readCommand
    where
      readCommand = do
        c <- hGetChar stdin
        case c of
          'h' -> return Help
          ' ' -> return Continue
          'n' -> return Continue
          'p' -> return Previous
          'q' -> return Cancel
          '\EOT' -> return Quit  -- Ctrl-D; arrives as a plain character in unbuffered mode
          _   -> getContinue


-- |
-- Create help File.
createHelp:: ScreenDimensions -> Clock.UTCTime -> FileStack -> FileStack
createHelp termSize currentTime stack =
    addFile file stack
    where
        file = mkFile termSize fInfo rawText
        rawText = Text.pack $
            reverseVideo
            ++ "=== HCat Help ==="
            ++ resetVideo
            ++ "\n\n"
            ++ usageText
            ++ "\n"
            ++ keysText
        fInfo = FileInfo {
            filePath = "Help"
          , fileSize = Text.length rawText
          , fileMTime = currentTime
          , fileReadable = False
          , fileWriteable = False
          , fileExecutable = False }


-- | Show and navigate pages.
-- Draws the current page, then waits for the next key or resize event.
showPages :: Chan Event -> FileStack -> IO ()
showPages events stack = do
        clearScreen
        TextIO.putStrLn $ pages !! page
        waitForEvent
        where
            continue = showPages events
            waitForEvent = do
                event <- readChan events
                case event of
                    ResizeEvent -> do
                        screenDims <- getTerminalSize
                        continue (resizeStack screenDims stack)
                    InputFailed err -> Exception.throwIO err
                    KeyEvent cmd -> handleCommand cmd
            handleCommand cmd =
                case cmd of
                    Help -> do
                        screenDims <- getTerminalSize
                        currentTime <- Clock.getCurrentTime
                        continue $ createHelp screenDims currentTime stack
                    Previous -> if isFirstPage
                                then beep >> continue stack
                                else continue (decPage stack)
                    Continue -> if isLastPage
                                then beep >> continue stack
                                else continue (incPage stack)
                    Cancel  -> maybe (return ()) continue (dropFile stack)
                    Quit    -> return ()
            beep :: IO ()
            beep = putStr "\a"
            page :: Int
            page = getPageNumber stack
            pages :: [Text.Text]
            pages = getText stack
            isFirstPage :: Bool
            isFirstPage = page == 0
            isLastPage :: Bool
            isLastPage = page + 1 == (length pages)


-- |
-- Group text into pages.
-- A group size below 1 is treated as 1, otherwise the recursion would never terminate.
groupsOf :: Int -> [a] -> [[a]]
groupsOf _ [] = []
groupsOf n elems
    | n < 1 = groupsOf 1 elems
groupsOf n elems =
    let (hd, tl) = splitAt n elems
    in hd : groupsOf n tl


-- |
-- Number of terminal columns a character takes:
-- 0 for combining marks, format and control characters,
-- 2 for East Asian wide and fullwidth characters and most emoji, 1 otherwise.
-- This is an approximation of wcwidth; terminals may differ for some emoji.
charWidth :: Char -> Int
charWidth c
    | Char.generalCategory c `elem` zeroWidthCategories = 0
    | any (\(lo, hi) -> code >= lo && code <= hi) wideRanges = 2
    | otherwise = 1
    where
        code = Char.ord c
        zeroWidthCategories =
            [Char.NonSpacingMark, Char.EnclosingMark, Char.Format, Char.Control]
        wideRanges =
            [ (0x1100, 0x115F)    -- Hangul Jamo initial consonants
            , (0x2329, 0x232A)    -- angle brackets
            , (0x2E80, 0x303E)    -- CJK radicals, Kangxi, CJK symbols and punctuation
            , (0x3041, 0x33FF)    -- Hiragana, Katakana, Bopomofo, CJK compatibility
            , (0x3400, 0x4DBF)    -- CJK unified ideographs extension A
            , (0x4E00, 0x9FFF)    -- CJK unified ideographs
            , (0xA000, 0xA4CF)    -- Yi
            , (0xAC00, 0xD7A3)    -- Hangul syllables
            , (0xF900, 0xFAFF)    -- CJK compatibility ideographs
            , (0xFE30, 0xFE4F)    -- CJK compatibility forms
            , (0xFF00, 0xFF60)    -- fullwidth forms
            , (0xFFE0, 0xFFE6)    -- fullwidth signs
            , (0x1F300, 0x1F64F)  -- pictographs and emoticons
            , (0x1F680, 0x1F6FF)  -- transport and map symbols
            , (0x1F900, 0x1F9FF)  -- supplemental symbols and pictographs
            , (0x20000, 0x2FFFD)  -- CJK unified ideographs extensions B and later
            , (0x30000, 0x3FFFD)  -- CJK unified ideographs extension G and later
            ]


-- |
-- Number of terminal columns a text takes, see 'charWidth'.
textWidth :: Text.Text -> Int
textWidth = sum . map charWidth . Text.unpack


-- |
-- Split a text after the longest prefix that fits into the given number of columns.
splitAtWidth :: Int -> Text.Text -> (Text.Text, Text.Text)
splitAtWidth columns line = Text.splitAt fitting line
    where
        fitting = length $ takeWhile (<= columns) $ scanl1 (+) $ map charWidth $ Text.unpack line


-- |
-- Number of columns between tab stops.
tabWidth :: Int
tabWidth = 8


-- |
-- Replace tabs by spaces up to the next tab stop.
expandTabs :: Text.Text -> Text.Text
expandTabs line
    | Text.any (== '\t') line = Text.pack $ go 0 (Text.unpack line)
    | otherwise = line
    where
        go _ [] = []
        go column ('\t' : rest) =
            let spaces = tabWidth - column `mod` tabWidth
            in replicate spaces ' ' ++ go (column + spaces) rest
        go column (c : rest) = c : go (column + charWidth c) rest


-- |
-- Turn a source line into the screen rows it takes: expand tabs, then wrap.
-- Pagination and 'repaginate' must both use this, so their row counts agree.
wrapLine :: Int -> Text.Text -> [Text.Text]
wrapLine columns = wordWrap columns . expandTabs


-- |
-- Wrap a line between words if possible, measuring in terminal columns (see 'charWidth').
-- A line length below 1 is treated as 1, otherwise the recursion would never terminate.
-- A character wider than the line still gets a row of its own.
wordWrap :: Int -> Text.Text -> [Text.Text]
wordWrap lineLength lineText
    | lineLength < 1 = wordWrap 1 lineText
    | textWidth lineText <= lineLength = [lineText]
    | otherwise =
        let
          (candidate, nextLines) = case splitAtWidth lineLength lineText of
              (prefix, rest) | Text.null prefix -> Text.splitAt 1 rest
              split -> split
          (firstLine, overflow) = softWrap candidate (Text.length candidate - 1)
          remaining = overflow <> nextLines
        in firstLine : if Text.null remaining then [] else wordWrap lineLength remaining
    where
      softWrap hardwrappedText textIndex
        | textIndex <= 0 = (hardwrappedText, Text.empty)
        | Text.index hardwrappedText textIndex == ' ' =
            let (wrappedLine, rest) =  Text.splitAt textIndex hardwrappedText
            in (wrappedLine, Text.tail rest)
        | otherwise = softWrap hardwrappedText (textIndex -1)


-- |
-- Record for screen dimensions.
data ScreenDimensions = ScreenDimensions {
    screenRows :: Int,
    screenColumns :: Int
  } deriving (Eq, Show)


-- |
-- Number of text rows on a page: the screen height minus the status line
-- and the empty line at the bottom, but at least one row.
pageRows :: ScreenDimensions -> Int
pageRows dims = max 1 (screenRows dims - 2)


-- |
-- Perform pagination of the text and add status line.
-- Take care of wrapping lines longer than the width of the terminal.
paginate :: ScreenDimensions -> FileInfo -> Text.Text -> [Text.Text]
paginate (ScreenDimensions rows cols) finfo text =
    let
        rows' = pageRows (ScreenDimensions rows cols)
        wrappedLines = concatMap (wrapLine cols) (Text.lines text)
        -- an empty text still gets one (empty) page, so there is always a page to show
        pageGroups = case groupsOf rows' wrappedLines of
            []     -> [[]]
            groups -> groups
        pages = map (Text.unlines . padTo rows') pageGroups
        pageCount = length pages
        statusLines = map (formatFileInfo finfo cols pageCount) [1..pageCount]
    in zipWith (<>) pages statusLines
    where
        padTo :: Int -> [Text.Text] -> [Text.Text]
        padTo lineCount rowsToPad =
            take lineCount $ rowsToPad <> repeat ""


{- |
Determine the size of the terminal.
This code depends on the OS and a tool named "tput".

>>> getTerminalSize
ScreenDimensions {screenRows = 67, screenColumns = 103}
-}
getTerminalSize :: IO ScreenDimensions
getTerminalSize =
    case System.Info.os of
        "darwin" -> tputScreenDimensions
        "linux"  -> tputScreenDimensions
        _other   -> pure $ ScreenDimensions 25 80
    where
        tputScreenDimensions :: IO ScreenDimensions
        tputScreenDimensions = do
            rowsOutput <- Process.readProcess "tput" ["lines"] ""
            colsOutput <- Process.readProcess "tput" ["cols"] ""
            let rows = read $ init rowsOutput
                cols = read $ init colsOutput
            return $ ScreenDimensions rows cols


-- |
-- Record holding the information required for the status line.
data FileInfo = FileInfo {
    filePath :: FilePath,       -- ^ path to the file
    fileSize :: Int,            -- ^ file size in bytes
    fileMTime :: Clock.UTCTime, -- ^ last modification time
    fileReadable :: Bool,       -- ^ is file readable
    fileWriteable :: Bool,      -- ^ is file writeable
    fileExecutable :: Bool      -- ^ is file executable
} deriving Show


{- |
Determine relevant information of the file to view.

>>>  fileInfo "src/HCat.hs"
FileInfo {filePath = "src/HCat.hs", fileSize = 8450, fileMTime = 2022-05-21 15:18:59.607415167 UTC, fileReadable = True, fileWriteable = True, fileExecutable = False}
-}
fileInfo :: FilePath -> IO  FileInfo
fileInfo filePath = do
    perms <- Directory.getPermissions filePath
    mtime <- Directory.getModificationTime filePath
    size <- fromIntegral <$> Directory.getFileSize filePath
    return FileInfo {
        filePath = filePath,
        fileSize = size,
        fileMTime = mtime,
        fileReadable = Directory.readable perms,
        fileWriteable = Directory.writable perms,
        fileExecutable = Directory.executable perms
    }


{- |
Format the status line.
Consider the case of terminal width less than the length of the status line.

In the first example maxWidth is set to 80 and the status line is truncated after the timestamp.
The trailing ... make this clear.

>>> finfo <- fileInfo "src/HCat.hs"
>>> formatFileInfo finfo 80 2 1
"\ESC[7msrc/HCat.hs | permissions: rw- | 8450 bytes | modified: 2022-05-21 15:18:59 |...\ESC[0m"

After increasing the linelength to 90 the complete status line can be rendered.

>>> formatFileInfo finfo 90 2 1
"\ESC[7msrc/HCat.hs | permissions: rw- | 8450 bytes | modified: 2022-05-21 15:18:59 | page: 1 of 2\ESC[0m"
-}
formatFileInfo :: FileInfo -> Int -> Int -> Int -> Text.Text
formatFileInfo FileInfo{..} maxWidth totalPages currentPage =
    let
        statusLine = Text.pack $
            Printf.printf
                "%s | permissions: %s | %d bytes | modified: %s | page: %d of %d"
                filePath
                permissionString
                fileSize
                timestamp
                currentPage
                totalPages
        permissionString = [ if fileReadable then 'r' else '-',
                             if fileWriteable then 'w' else '-',
                             if fileExecutable then 'x' else '-' ]
        timestamp = TimeFormat.formatTime TimeFormat.defaultTimeLocale "%F %T" fileMTime
    in invertText (truncateStatus statusLine)
    where
        invertText inputStr =
            Text.pack reverseVideo <> inputStr <> Text.pack resetVideo
        truncateStatus statusLine
          | maxWidth <= 3 = ""
          | textWidth statusLine > maxWidth =
                fst (splitAtWidth (maxWidth - 3) statusLine) <> "..."
          | otherwise = statusLine

