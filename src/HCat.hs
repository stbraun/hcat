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
import qualified System.IO.Error as IOError
import qualified System.Environment as Env
import qualified Data.ByteString as BS
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import qualified Control.Exception as Exception
import qualified Data.Time as Time
import qualified Data.Time.Clock as Clock
import qualified Data.Time.Format as TimeFormat
import qualified Data.Time.Clock.POSIX as PosixClock
import qualified System.Directory as Directory
import qualified Text.Printf as Printf


-- |
-- File represents a text and its current page counter.
data File = File {
    currentPage :: Int,
    text        :: [Text.Text]
} deriving Show


-- |
-- A stack of files; the top-level file is the one shown.
-- The stack is never empty: dropping the last file yields Nothing.
newtype FileStack = FileStack (NonEmpty File)
    deriving Show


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
    | otherwise = File (1 + currentPage f) (text f)


-- |
-- Decrement page counter of given File.
-- If page counter is zero just leave it.
decCurrentPage :: File -> File
decCurrentPage f
    | currentPage f == 0 = f
    | otherwise = File ((currentPage f) - 1) (text f)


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
    targetFilePath <- eitherToErr =<< handleArgs
    contents <- decodeText <$> BS.readFile targetFilePath
    termSize <- getTerminalSize
    hSetBuffering stdout NoBuffering
    finfo <- fileInfo targetFilePath
    let pages = paginate termSize finfo contents
    withRawInput $ showPages (singletonStack (File 0 pages))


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
-- Takes an Either and throws an exception in error case (Left).
-- Otherwise returns the Right value.
eitherToErr :: Show a => Either a b -> IO b
eitherToErr (Right a) = return a
eitherToErr (Left e) = Exception.throwIO . IOError.userError $ show e


-- |
-- Parses and validates the command line arguments.
handleArgs :: IO (Either String FilePath)
handleArgs =
    parseArgs <$> Env.getArgs
    where
        parseArgs argumentList =
            case argumentList of
                [] -> Left "No arguments provided!"
                [fname] -> Right fname
                _   -> Left "Multiple files not supported."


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
        file = File {
            currentPage = 0
          , text = paginate termSize fInfo rawText }
        rawText = Text.pack $
            reverseVideo
            ++ "=== HCat Help ==="
            ++ resetVideo
            ++ "\n\nusage: hcat <filepath>\n\n"
            ++ "Commands:\n"
            ++ "h - show this help\n"
            ++ "<space> - next page\n"
            ++ "n - next page\n"
            ++ "p - previous page\n"
            ++ "q - quit current file\n"
            ++ "Ctrl-D - quit hcat\n"
        fInfo = FileInfo {
            filePath = "Help"
          , fileSize = Text.length rawText
          , fileMTime = currentTime
          , fileReadable = False
          , fileWriteable = False
          , fileExecutable = False }


-- | Show and navigate pages.
showPages :: FileStack -> IO ()
showPages stack = do
        clearScreen
        TextIO.putStrLn $ pages !! page
        cont <- getContinue
        case cont of
            Help -> do
                screenDims <- getTerminalSize
                currentTime <- Clock.getCurrentTime
                showPages $ createHelp screenDims currentTime stack
            Previous -> if isFirstPage
                        then (do
                                beep
                                showPages stack)
                        else showPages (decPage stack)
            Continue -> if isLastPage
                        then (do
                                beep
                                showPages stack)
                        else (showPages (incPage stack))
            Cancel  -> maybe (return ()) showPages (dropFile stack)
            Quit    -> return ()
        where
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
-- Wrap a line between words if possible.
-- A line length below 1 is treated as 1, otherwise the recursion would never terminate.
wordWrap :: Int -> Text.Text -> [Text.Text]
wordWrap lineLength lineText
    | lineLength < 1 = wordWrap 1 lineText
    | Text.length lineText <= lineLength = [lineText]
    | otherwise =
        let
          (candidate, nextLines) = Text.splitAt lineLength lineText
          (firstLine, overflow) = softWrap candidate (Text.length candidate - 1)
        in firstLine : wordWrap lineLength (overflow <> nextLines)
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
  } deriving Show


-- |
-- Perform pagination of the text and add status line.
-- Take care of wrapping lines longer than the width of the terminal.
paginate :: ScreenDimensions -> FileInfo -> Text.Text -> [Text.Text]
paginate (ScreenDimensions rows cols) finfo text =
    let
        -- consider status line and empty line at bottom, but keep at least one text row
        rows' = max 1 (rows - 2)
        wrappedLines = concatMap (wordWrap cols) (Text.lines text)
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
            lines <- Process.readProcess "tput" ["lines"] ""
            cols  <- Process.readProcess "tput" ["cols"] ""
            let lines' = read $ init lines
                cols'  = read $ init cols
            return $ ScreenDimensions lines' cols'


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
            let
                reverseVideo = "\^[[7m"
                resetVideo = "\^[[0m"
            in reverseVideo <> inputStr <> resetVideo
        truncateStatus statusLine
          | maxWidth <= 3 = ""
          | Text.length statusLine > maxWidth =
                Text.take (maxWidth - 3) statusLine <> "..."
          | otherwise = statusLine

