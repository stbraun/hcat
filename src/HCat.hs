-- |
-- This module provides a pager or cat utility.
-- The text is broken into pages based on the terminal size.
-- Forward and backward scrolling by page and by line,
-- and jumps to the start, the end or a line number are supported.

{-# LANGUAGE OverloadedStrings #-}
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
import Data.Maybe (fromMaybe, isJust)
import Text.Read (readMaybe)
import qualified System.Posix.Signals.Exts as Signals
import qualified Data.Time.Clock as Clock
import qualified Data.Time.Format as TimeFormat
import qualified System.Directory as Directory
import qualified Text.Printf as Printf


-- |
-- File represents a text wrapped into screen rows for the current terminal size,
-- and the row shown at the top of the screen.
-- The source is kept so the rows can be rendered again when the terminal is resized.
data File = File {
    topRow      :: Int,               -- ^ index of the row shown at the top of the screen
    rows        :: [Row],             -- ^ the text wrapped into screen rows
    rowCount    :: Int,               -- ^ number of rows
    lineCount   :: Int,               -- ^ number of source lines
    fileSource  :: FileSource,
    renderedFor :: ScreenDimensions   -- ^ screen size the rows were rendered for
} deriving Show


-- |
-- A screen row and the number (from 1) of the source line it belongs to.
data Row = Row {
    rowLine :: Int,
    rowText :: Text.Text
} deriving (Eq, Show)


-- |
-- The unrendered text of a File and the information for its status line.
data FileSource = FileSource {
    sourceInfo :: FileInfo,
    sourceText :: Text.Text
} deriving Show


-- |
-- Create a File showing its first row, rendered for the given screen size.
mkFile :: ScreenDimensions -> FileInfo -> Text.Text -> File
mkFile dims finfo contents = File {
        topRow = 0,
        rows = rendered,
        rowCount = length rendered,
        lineCount = length sourceLines,
        fileSource = FileSource finfo contents,
        renderedFor = dims
    }
    where
        sourceLines = Text.lines contents
        rendered = renderRows (screenColumns dims) sourceLines


-- |
-- Wrap source lines into screen rows of the given width, numbering the lines from 1.
-- Every source line gives at least one row.
renderRows :: Int -> [Text.Text] -> [Row]
renderRows cols sourceLines =
    [ Row n row | (n, line) <- zip [1 ..] sourceLines, row <- wrapLine cols line ]


-- |
-- Render the rows of a File again for a new screen size.
-- The new top row is the first row of the source line
-- that was at the top of the screen, so the view keeps its place.
repaginate :: ScreenDimensions -> File -> File
repaginate newDims f = case drop (topRow f) (rows f) of
    (Row topLine _ : _) -> jumpToLine topLine resized
    []                  -> resized
    where
        FileSource finfo contents = fileSource f
        resized = mkFile newDims finfo contents


-- |
-- The largest top row: the last screen shows the last rows of the text.
maxTopRow :: File -> Int
maxTopRow f = max 0 (rowCount f - pageRows (renderedFor f))


-- |
-- Move the top row by the given number of rows (negative: back),
-- staying between the first row and 'maxTopRow'.
scrollBy :: Int -> File -> File
scrollBy n f = f { topRow = max 0 (min (maxTopRow f) (topRow f + n)) }


-- |
-- Put the first row of the given source line (from 1) at the top of the screen,
-- as far as 'maxTopRow' allows. Line numbers past the end go to the end of the text.
jumpToLine :: Int -> File -> File
jumpToLine n f = scrollBy 0 f { topRow = length $ takeWhile ((< n) . rowLine) (rows f) }


-- |
-- Show the last screen of the text.
jumpToEnd :: File -> File
jumpToEnd f = f { topRow = maxTopRow f }


-- |
-- The rows shown on the screen.
visibleRows :: File -> [Row]
visibleRows f = take (pageRows (renderedFor f)) (drop (topRow f) (rows f))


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
-- Scroll the top-level file by the given number of rows, see 'scrollBy'.
scrollTop :: Int -> FileStack -> FileStack
scrollTop n = modifyTop (scrollBy n)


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
    , "  j, enter, down arrow"
    , "             next line"
    , "  k, up arrow"
    , "             previous line"
    , "  gg         first line"
    , "  G          last line"
    , "  <N>G, <N>gg"
    , "             line N"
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
data ContinueCancel
    = Help | PreviousPage | NextPage | PreviousLine | NextLine
    | GoToLine Int    -- ^ show the source line with this number (from 1) at the top
    | GoToEnd         -- ^ show the last screen
    | Cancel | Quit
    deriving (Eq, Show)


-- |
-- The keys typed so far of a command that takes more than one key:
-- a count (the digits before G or gg) and a first g.
data PendingKeys = PendingKeys {
    pendingCount :: Maybe Int,
    pendingG     :: Bool
} deriving (Eq, Show)


-- |
-- No keys pending.
noPendingKeys :: PendingKeys
noPendingKeys = PendingKeys Nothing False


-- |
-- Decode a key, given the keys typed before it (vi style):
-- either a command, or the keys still pending (Left).
-- A count only applies to G and gg; other keys drop it.
-- A g followed by a key other than g is dropped, and that key is decoded on its own.
-- Keys without a command drop the pending keys.
decodeKey :: PendingKeys -> Char -> Either PendingKeys ContinueCancel
decodeKey pending c
    | c == 'g' && pendingG pending = Right (GoToLine (fromMaybe 1 count))
    | c == 'g' = Left pending { pendingG = True }
    | pendingG pending = decodeKey noPendingKeys c
    | c == 'G' = Right (maybe GoToEnd GoToLine count)
    | Char.isDigit c && (c /= '0' || isJust count) =
        Left pending { pendingCount = Just (addDigit (fromMaybe 0 count)) }
    | otherwise = maybe (Left noPendingKeys) Right (lookup c singleKeys)
    where
        count = pendingCount pending
        -- capped so that the count cannot overflow
        addDigit n = min 1000000000 n * 10 + Char.digitToInt c
        singleKeys =
            [ ('h', Help)
            , (' ', NextPage)
            , ('n', NextPage)
            , ('p', PreviousPage)
            , ('j', NextLine)
            , ('\n', NextLine)
            , ('k', PreviousLine)
            , ('q', Cancel)
            , ('\EOT', Quit)  -- Ctrl-D; arrives as a plain character in unbuffered mode
            ]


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
-- Commands of several keys (G and gg with a count) are decoded by 'decodeKey'.
getContinue :: IO ContinueCancel
getContinue = readKeys noPendingKeys
    where
      readKeys pending = do
        eof <- hIsEOF stdin
        if eof then return Quit else do
          c <- hGetChar stdin
          if c == '\ESC'
            then readEscape
            else either readKeys return (decodeKey pending c)
      -- Arrow keys send ESC [ A or ESC O A (up) and ESC [ B or ESC O B (down).
      -- A lone ESC, or one followed by another sequence, is ignored.
      -- ESC drops the pending keys.
      readEscape = do
        sequenceFollows <- hWaitForInput stdin 50
        if not sequenceFollows then getContinue else do
          c1 <- hGetChar stdin
          if c1 `notElem` ['[', 'O'] then getContinue else do
            c2 <- hGetChar stdin
            case c2 of
              'A' -> return PreviousLine
              'B' -> return NextLine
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


-- | Show and navigate the top-level file.
-- Draws the current screen, then waits for the next key or resize event.
showPages :: Chan Event -> FileStack -> IO ()
showPages events stack = do
        clearScreen
        TextIO.putStrLn $ renderScreen current
        waitForEvent
        where
            continue = showPages events
            current = topFile stack
            pageSize = pageRows (renderedFor current)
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
                    PreviousPage -> scroll (negate pageSize)
                    NextPage     -> scroll pageSize
                    PreviousLine -> scroll (-1)
                    NextLine     -> scroll 1
                    GoToLine n   -> move (jumpToLine n)
                    GoToEnd      -> move jumpToEnd
                    Cancel  -> maybe (return ()) continue (dropFile stack)
                    Quit    -> return ()
            scroll n = move (scrollBy n)
            -- move the top-level file, or beep if that changes nothing
            move g =
                let moved = modifyTop g stack
                in if topRow (topFile moved) == topRow current
                    then beep >> continue stack
                    else continue moved
            beep :: IO ()
            beep = putStr "\a"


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
-- The longest end of a text that fits into the given number of columns.
takeEndWidth :: Int -> Text.Text -> Text.Text
takeEndWidth columns line = Text.drop (Text.length line - fitting) line
    where
        fitting = length $ takeWhile (<= columns) $ scanl1 (+) $ map charWidth $ reverse $ Text.unpack line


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
-- 'renderRows' uses this for every source line.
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
-- Render the screen of a File: its visible rows, padded to the page height,
-- and the status line.
renderScreen :: File -> Text.Text
renderScreen f =
    Text.unlines (padTo (pageRows dims) (map rowText visible))
        <> formatFileInfo finfo (screenColumns dims) (lineCount f) shownLines
    where
        dims = renderedFor f
        finfo = sourceInfo (fileSource f)
        visible = visibleRows f
        shownLines = case visible of
            [] -> Nothing
            (r : _) -> Just (rowLine r, rowLine (last visible))
        padTo :: Int -> [Text.Text] -> [Text.Text]
        padTo n rowsToPad = take n $ rowsToPad <> repeat ""


-- |
-- Determine the size of the terminal with the tool "tput" on macOS and Linux.
-- On other systems, or when tput cannot tell (e.g. without $TERM),
-- a 25 x 80 terminal is assumed.
getTerminalSize :: IO ScreenDimensions
getTerminalSize =
    case System.Info.os of
        "darwin" -> tputScreenDimensions
        "linux"  -> tputScreenDimensions
        _other   -> pure fallback
    where
        fallback = ScreenDimensions 25 80
        -- Without $TERM tput fails (with a message on stderr), so it is not asked.
        tputScreenDimensions :: IO ScreenDimensions
        tputScreenDimensions = do
            term <- Env.lookupEnv "TERM"
            case term of
                Just t | not (null t) ->
                    ScreenDimensions
                        <$> tputValue "lines" (screenRows fallback)
                        <*> tputValue "cols" (screenColumns fallback)
                _ -> pure fallback
        -- The value tput reports, or the default if tput is missing, fails
        -- or reports no positive number.
        -- stderr stays the terminal: tput reads the size from it.
        tputValue :: String -> Int -> IO Int
        tputValue capability def = do
            result <- Exception.try (Process.readProcess "tput" [capability] "")
                :: IO (Either Exception.IOException String)
            return $ case result of
                Right out | Just n <- readMaybe out, n > 0 -> n
                _                                         -> def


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


-- |
-- Determine the information for the status line of the file to view:
-- its size in bytes, modification time and permissions.
fileInfo :: FilePath -> IO FileInfo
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


-- |
-- The least number of spaces between the line numbers and the other fields of the status line.
statusGap :: Int
statusGap = 3


-- |
-- Format the status line for the given screen width, total number of source lines
-- and the first and last source line on the screen (Nothing if none is shown),
-- in reverse video:
--
-- > path | rw- | 1234 bytes | 2026-01-31 12:00:00          lines: 1-23 of 120
--
-- with the permissions (read, write, execute) and the modification time.
-- The line fills the screen width except the last column, so a terminal that measures
-- a character wider than 'charWidth' does still not wrap it; the line numbers are
-- at its right end, at least 'statusGap' columns after the other fields.
--
-- If the line is wider than the screen, the line numbers are kept and the rest gives way:
-- first the path is shortened from the left (to "...", keeping at least the file name),
-- then the modification time, the permissions and the size are left out in turn.
-- Only if the file name and the line numbers alone do not fit,
-- the line is cut off and ends with "...".
formatFileInfo :: FileInfo -> Int -> Int -> Maybe (Int, Int) -> Text.Text
formatFileInfo FileInfo{..} maxWidth totalLines shownLines =
    invertText $ case [ line | Just line <- map fitPath fieldChoices ] of
        (line : _) -> line
        []         -> cutOff (statusLine minimalPath [])
    where
        invertText inputStr =
            Text.pack reverseVideo <> inputStr <> Text.pack resetVideo
        path = Text.pack filePath
        lineWidth = maxWidth - 1
        fieldsText p fields = Text.intercalate " | " (p : fields)
        -- the fields on the left, the line numbers on the right, padded to the line width
        statusLine p fields =
            let left = fieldsText p fields
                gap = max statusGap (lineWidth - textWidth left - textWidth position)
            in left <> Text.replicate gap " " <> position
        -- the fields to show, from all to none, leaving out the least useful first
        fieldChoices = [ [perms, size, modified], [perms, size], [size], [] ]
        -- the line with these fields and the path as long as fits, if the file name fits
        fitPath fields
            | textWidth path <= room = Just (statusLine path fields)
            | textWidth minimalPath <= room = Just (statusLine (shortenPath room) fields)
            | otherwise = Nothing
            where room = lineWidth - textWidth (fieldsText Text.empty fields)
                                   - statusGap - textWidth position
        -- the shortest form of the path: the file name, after "..." if it has directories
        minimalPath = shortenPath 0
        -- "..." and the end of the path in the given width, but at least the file name
        shortenPath width
            | Text.null directories = path
            | otherwise = ellipsis <> takeEndWidth (max (width - textWidth ellipsis) (textWidth name + 1)) path
            where (directories, name) = Text.breakOnEnd "/" path
        cutOff line
            | lineWidth <= 3 = ""
            | textWidth line > lineWidth = fst (splitAtWidth (lineWidth - 3) line) <> ellipsis
            | otherwise = line
        ellipsis = "..."
        perms = Text.pack
                    [ if fileReadable then 'r' else '-',
                      if fileWriteable then 'w' else '-',
                      if fileExecutable then 'x' else '-' ]
        size = Text.pack $ show fileSize ++ " bytes"
        modified = Text.pack $
                    TimeFormat.formatTime TimeFormat.defaultTimeLocale "%F %T" fileMTime
        position = Text.pack $ case shownLines of
            Nothing -> "lines: 0 of " ++ show totalLines
            Just (from, to) -> Printf.printf "lines: %d-%d of %d" from to totalLines
