module Specs (
          specHCat
        )
    where

import qualified Data.ByteString as BS
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as Text
import qualified Data.Time.Clock as Clock
import Data.Time.Calendar.OrdinalDate as OD

import Test.Hspec

import HCat


-- |
-- Test specifications for HCat module.
specHCat :: Spec
specHCat = do
    describe "parseArgs" $ do
        it "shall view the given file." $
            parseArgs ["notes.txt"] `shouldBe` Right (ViewFile "notes.txt")
        it "shall show the help for -h and --help." $
            map parseArgs [["-h"], ["--help"]] `shouldBe` replicate 2 (Right ShowHelp)
        it "shall show the version for -V and --version." $
            map parseArgs [["-V"], ["--version"]] `shouldBe` replicate 2 (Right ShowVersion)
        it "shall prefer help over a file name and other arguments." $
            parseArgs ["notes.txt", "--help", "more.txt"] `shouldBe` Right ShowHelp
        it "shall take the argument after -- as file name, even if it starts with -." $
            parseArgs ["--", "-notes.txt"] `shouldBe` Right (ViewFile "-notes.txt")
        it "shall not treat --help after -- as an option." $
            parseArgs ["--", "--help"] `shouldBe` Right (ViewFile "--help")
        it "shall reject unknown options." $
            parseArgs ["-x"] `shouldBe` Left "unknown option: -x"
        it "shall reject a missing file name." $
            parseArgs [] `shouldBe` Left "no file given"
        it "shall reject more than one file." $
            parseArgs ["a.txt", "b.txt"] `shouldSatisfy` either (const True) (const False)
    describe "versionText" $ do
        it "shall name the program and its version." $
            versionText `shouldSatisfy` (\v -> take 5 v == "hcat " && length v > 5)
    describe "mkFile" $ do
        let
            sampleText = Text.pack "line1\nline2\nline3\nline4\nline5\nline6\nline7"
        it "shall give one row per short line." $
            rowCount (mkFile ScreenDimensions {screenRows=9, screenColumns=40} fInfo sampleText)
                `shouldBe` 7
        it "shall wrap lines longer than the screen width into several rows." $
            rowCount (mkFile ScreenDimensions {screenRows=9, screenColumns=4} fInfo sampleText)
                `shouldBe` 14
        it "shall number the rows by their source line." $
            map rowLine (rows (mkFile ScreenDimensions {screenRows=9, screenColumns=4} fInfo sampleText))
                `shouldBe` concatMap (replicate 2) [1 .. 7]
        it "shall terminate if the terminal has no columns." $
            rowCount (mkFile ScreenDimensions {screenRows=9, screenColumns=0} fInfo sampleText)
                `shouldBe` 35
        it "shall count the source lines." $
            lineCount (mkFile ScreenDimensions {screenRows=9, screenColumns=4} fInfo sampleText)
                `shouldBe` 7
        it "shall start at the first row." $
            topRow (mkFile ScreenDimensions {screenRows=9, screenColumns=40} fInfo sampleText)
                `shouldBe` 0
    describe "renderScreen" $ do
        let screen = ScreenDimensions {screenRows=(5+2), screenColumns=120}
        it "shall show the page height in rows plus the status line." $
            length (Text.lines (renderScreen (mkFile screen fInfo numberedText)))
                `shouldBe` 6
        it "shall pad a short text to the page height." $
            length (Text.lines (renderScreen (mkFile screen fInfo (Text.pack "one\ntwo"))))
                `shouldBe` 6
        it "shall show the rows from the top row on." $
            take 2 (Text.lines (renderScreen (scrollBy 3 (mkFile screen fInfo numberedText))))
                `shouldBe` map Text.pack ["4", "5"]
        it "shall show the lines on the screen in the status line." $
            renderScreen (scrollBy 3 (mkFile screen fInfo numberedText))
                `shouldSatisfy` contains "lines: 4-8 of 100"
        it "shall show the status line for an empty text." $
            renderScreen (mkFile screen fInfo Text.empty)
                `shouldSatisfy` contains "lines: 0 of 0"
        it "shall show one row on a terminal with 2 rows or less." $
            length (Text.lines (renderScreen (mkFile screen {screenRows=2} fInfo numberedText)))
                `shouldBe` 2
    describe "scrollBy" $ do
        -- 7 screen rows give 5 text rows, so the last screen starts at row 95.
        let numbered = mkFile ScreenDimensions {screenRows=7, screenColumns=80} fInfo numberedText
        it "shall scroll forward by the given number of rows." $
            topRow (scrollBy 1 numbered) `shouldBe` 1
        it "shall scroll back by a negative number of rows." $
            topRow (scrollBy (-2) (scrollBy 10 numbered)) `shouldBe` 8
        it "shall not scroll before the first row." $
            topRow (scrollBy (-1) numbered) `shouldBe` 0
        it "shall not scroll beyond the last screen." $
            topRow (scrollBy 1000 numbered) `shouldBe` 95
        it "shall not scroll a text shorter than the screen." $
            topRow (scrollBy 1 (mkFile ScreenDimensions {screenRows=7, screenColumns=80} fInfo (Text.pack "a\nb")))
                `shouldBe` 0
    describe "jumpToLine" $ do
        -- 7 screen rows give 5 text rows, so the last screen starts at row 95.
        let numbered = mkFile ScreenDimensions {screenRows=7, screenColumns=80} fInfo numberedText
        it "shall show the given line at the top." $
            firstRow (jumpToLine 42 (scrollBy 10 numbered)) `shouldBe` Text.pack "42"
        it "shall go to the first row for line 1." $
            topRow (jumpToLine 1 (scrollBy 10 numbered)) `shouldBe` 0
        it "shall not scroll beyond the last screen." $
            topRow (jumpToLine 99 numbered) `shouldBe` 95
        it "shall go to the end for lines past the end." $
            topRow (jumpToLine 1000 numbered) `shouldBe` 95
        it "shall show a wrapped line from its first row." $
            firstRow (jumpToLine 3 (mkFile ScreenDimensions {screenRows=30, screenColumns=10} fInfo wrappingText))
                `shouldBe` Text.pack "line 3"
    describe "jumpToEnd" $ do
        it "shall show the last screen." $
            topRow (jumpToEnd (mkFile ScreenDimensions {screenRows=7, screenColumns=80} fInfo numberedText))
                `shouldBe` 95
        it "shall stay at the first row for a text shorter than the screen." $
            topRow (jumpToEnd (mkFile ScreenDimensions {screenRows=7, screenColumns=80} fInfo (Text.pack "a\nb")))
                `shouldBe` 0
    describe "decodeKey" $ do
        let decodeKeys = go noPendingKeys
              where go keys (c : cs) = either (`go` cs) Right (decodeKey keys c)
                    go keys []       = Left keys
        it "shall decode single keys." $
            map (decodeKeys . (: [])) " jkq" `shouldBe` map Right [NextPage, NextLine, PreviousLine, Cancel]
        it "shall decode G as the end." $
            decodeKeys "G" `shouldBe` Right GoToEnd
        it "shall decode gg as the first line." $
            decodeKeys "gg" `shouldBe` Right (GoToLine 1)
        it "shall decode a count before G as a line number." $
            decodeKeys "123G" `shouldBe` Right (GoToLine 123)
        it "shall decode a count before gg as a line number." $
            decodeKeys "17gg" `shouldBe` Right (GoToLine 17)
        it "shall wait for more keys after a count or a g." $
            decodeKeys "12g" `shouldBe` Left PendingKeys {pendingCount = Just 12, pendingG = True}
        it "shall drop the count before other keys." $
            decodeKeys "5jG" `shouldBe` Right NextLine
        it "shall decode the key after a single g on its own." $
            decodeKeys "gj" `shouldBe` Right NextLine
        it "shall drop pending keys on unknown keys." $
            decodeKeys "5x" `shouldBe` Left noPendingKeys
        it "shall not start a count with 0." $
            decodeKeys "0" `shouldBe` Left noPendingKeys
        it "shall accept 0 inside a count." $
            decodeKeys "10G" `shouldBe` Right (GoToLine 10)
        it "shall not overflow on very long counts." $
            (case decodeKeys (replicate 40 '9' ++ "G") of
                Right (GoToLine n) -> n > 0
                _                  -> False) `shouldBe` True
    describe "scrollTop" $ do
        it "shall scroll the top-level file only." $
            (map topRow $ NonEmpty.toList $ getFileStack $ scrollTop 2 (stack 0))
                `shouldBe` [2, 0]
    describe "decodeText" $ do
        it "shall decode valid UTF-8." $
            decodeText (BS.pack [0x63, 0x61, 0x66, 0xC3, 0xA9])
                `shouldBe` Text.pack "caf\233"
        it "shall replace invalid UTF-8 bytes instead of failing." $
            decodeText (BS.pack [0x63, 0x61, 0x66, 0xE9])
                `shouldBe` Text.pack "caf\65533"
    describe "formatFileInfo" $ do
        -- Consider reverseVideo and resetVideo sequence (4 chars) at start resp. end of text!
        it "shall not truncate statusline if screen is wide enough." $
            (formatFileInfo fInfo 120 1 (Just (1, 1))) `shouldNotSatisfy`
                (contains "...")
        it "shall truncate statusline if screen is not wide enough." $
            (formatFileInfo fInfo 20 1 (Just (1, 1))) `shouldSatisfy`
                (contains "...")
        it "shall insert the lines shown and the number of lines." $
            (formatFileInfo fInfo 120 23 (Just (1, 5)))
                `shouldSatisfy` contains "lines: 1-5 of 23"
        it "shall truncate a statusline with wide characters to the screen width." $
            -- strip the reverse video and reset sequences (4 characters each)
            (textWidth $ Text.drop 4 $ Text.dropEnd 4 $
                formatFileInfo fInfo {filePath = replicate 30 '\x65E5'} 40 1 (Just (1, 1)))
                `shouldSatisfy` (<= 40)
        -- the fields of fInfo with "lines: 1-5 of 23" need 68 columns (with the gap of 3),
        -- the status line fills the width except the last column
        it "shall fill the screen width except the last column." $
            (statusText $ formatFileInfo fInfo 120 23 (Just (1, 5)))
                `shouldBe` padded 120 "myFile.txt | r-- | 42 bytes | 2022-04-21 02:00:00" "lines: 1-5 of 23"
        it "shall shorten a long path from the left and keep all fields." $
            (statusText $ formatFileInfo fInfo {filePath = longPath} 120 23 (Just (1, 5)))
                `shouldSatisfy` (\line -> textWidth line == 119
                                    && Text.isPrefixOf (Text.pack "...") line
                                    && all (`contains` line) ["dddd/myFile.txt", "2022-04-21 02:00:00", "lines: 1-5 of 23"])
        it "shall show all fields on 80 columns for a short path." $
            (statusText $ formatFileInfo fInfo 80 100 (Just (91, 100)))
                `shouldBe` padded 80 "myFile.txt | r-- | 42 bytes | 2022-04-21 02:00:00" "lines: 91-100 of 100"
        it "shall leave out the modification time before cutting the line numbers." $
            (statusText $ formatFileInfo fInfo 60 23 (Just (1, 5)))
                `shouldBe` padded 60 "myFile.txt | r-- | 42 bytes" "lines: 1-5 of 23"
        it "shall leave out the permissions if the screen is narrower." $
            (statusText $ formatFileInfo fInfo 42 23 (Just (1, 5)))
                `shouldBe` padded 42 "myFile.txt | 42 bytes" "lines: 1-5 of 23"
        it "shall keep the file name when shortening the path." $
            (statusText $ formatFileInfo fInfo {filePath = longPath} 45 23 (Just (1, 5)))
                `shouldBe` padded 45 ".../myFile.txt | 42 bytes" "lines: 1-5 of 23"
        it "shall contain the file path." $
            (formatFileInfo fInfo 120 23 (Just (1, 5))) `shouldSatisfy`
                (contains $ filePath fInfo)
        it "shall contain the file size." $
            (formatFileInfo fInfo 120 23 (Just (1, 5))) `shouldSatisfy`
                (contains $ show $ fileSize fInfo)
    describe "wordWrap" $ do
        it "shall wrap the line at the last possible word." $
            (wordWrap 11 (Text.pack "This is a line.") !! 1)
                `shouldBe` (Text.pack "line.")
        it "shall not wrap if the line is longer than the text." $
            (length $ wordWrap 16 (Text.pack "This is a line."))
                `shouldBe` 1
        it "shall not wrap if the line is as long as the text." $
            (length $ wordWrap 15 (Text.pack "This is a line."))
                `shouldBe` 1
        it "shall hard wrap if the line is shorter than the first word of the text." $
            (wordWrap 11 (Text.pack "This-is-a-line.") !! 1)
                `shouldBe` (Text.pack "ine.")
        it "shall treat a line length below 1 as 1." $
            wordWrap 0 (Text.pack "abc")
                `shouldBe` map Text.pack ["a", "b", "c"]
    describe "charWidth" $ do
        it "shall give 1 column for ASCII letters." $
            charWidth 'a' `shouldBe` 1
        it "shall give 2 columns for CJK ideographs." $
            charWidth '\x65E5' `shouldBe` 2
        it "shall give 2 columns for emoji." $
            charWidth '\x1F600' `shouldBe` 2
        it "shall give 0 columns for combining marks." $
            charWidth '\x0301' `shouldBe` 0
    describe "expandTabs" $ do
        it "shall expand a tab up to the next tab stop." $
            expandTabs (Text.pack "a\tb") `shouldBe` Text.pack ("a" ++ replicate 7 ' ' ++ "b")
        it "shall expand a tab at a tab stop to 8 spaces." $
            expandTabs (Text.pack "\tb") `shouldBe` Text.pack (replicate 8 ' ' ++ "b")
        it "shall count wide characters when finding the next tab stop." $
            expandTabs (Text.pack "\x65E5\tb") `shouldBe` Text.pack ("\x65E5" ++ replicate 6 ' ' ++ "b")
    describe "wordWrap with wide characters" $ do
        it "shall wrap by columns, not by characters." $
            wordWrap 4 (Text.pack "\x65E5\x672C\x8A9E") `shouldBe` map Text.pack ["\x65E5\x672C", "\x8A9E"]
        it "shall put a character wider than the line on a row of its own." $
            wordWrap 1 (Text.pack "\x65E5\x672C") `shouldBe` map Text.pack ["\x65E5", "\x672C"]
        it "shall keep combining marks with their base character." $
            wordWrap 1 (Text.pack "e\x0301") `shouldBe` [Text.pack "e\x0301"]
    describe "mkFile with tabs" $ do
        it "shall count tabs as spaces up to the next tab stop when wrapping." $
            -- "\tline" takes 12 columns, so each line wraps into 2 rows on a 10 column screen.
            rowCount (mkFile ScreenDimensions {screenRows=9, screenColumns=10} fInfo
                (Text.unlines (replicate 7 (Text.pack "\tline"))))
                `shouldBe` 14
    describe "repaginate" $ do
        -- 30 rows give 28 text rows per screen, 10 rows give 8.
        let numbered = mkFile ScreenDimensions {screenRows=30, screenColumns=80} fInfo numberedText
        it "shall keep the top line when the screen gets smaller." $
            firstRow (repaginate ScreenDimensions {screenRows=10, screenColumns=80} (scrollBy 56 numbered))
                `shouldBe` Text.pack "57"
        it "shall keep the top line when the screen gets larger." $
            firstRow (repaginate ScreenDimensions {screenRows=40, screenColumns=80} (scrollBy 58 numbered))
                `shouldBe` Text.pack "59"
        it "shall not scroll beyond the last screen." $
            topRow (repaginate ScreenDimensions {screenRows=200, screenColumns=80} (scrollBy 50 numbered))
                `shouldBe` 0
        it "shall keep the top line when the lines wrap differently." $
            firstRow (repaginate ScreenDimensions {screenRows=30, screenColumns=10}
                       (scrollBy 28 (mkFile ScreenDimensions {screenRows=30, screenColumns=80} fInfo wrappingText)))
                `shouldBe` Text.pack "line 29"
        it "shall show a wrapped top line from its first row." $
            firstRow (repaginate ScreenDimensions {screenRows=30, screenColumns=10}
                       (scrollBy 1 (mkFile ScreenDimensions {screenRows=30, screenColumns=10} fInfo wrappingText)))
                `shouldBe` Text.pack "line 1"
        it "shall remember the new screen size." $
            renderedFor (repaginate ScreenDimensions {screenRows=10, screenColumns=40} numbered)
                `shouldBe` ScreenDimensions {screenRows=10, screenColumns=40}
    describe "resizeStack" $ do
        it "shall render all files for the new screen size." $
            (map renderedFor $ NonEmpty.toList $ getFileStack $
                resizeStack ScreenDimensions {screenRows=10, screenColumns=40} (stack 0))
                `shouldBe` replicate 2 ScreenDimensions {screenRows=10, screenColumns=40}
    describe "addFile" $ do
        it "shall put the new file on top of the stack." $
            (firstRow $ topFile $ addFile (textFile (Text.pack "New.")) (stack 0)) `shouldBe` Text.pack "New."
        it "shall increase the stack size by one." $
            (stackSize $ addFile (textFile (Text.pack "New.")) (stack 0)) `shouldBe` 3
    describe "dropFile" $ do
        it "shall remove the top-level file." $
            (firstRow . topFile <$> dropFile (stack 0)) `shouldBe` Just (Text.pack "A first line.")
        it "shall return Nothing when dropping the last file." $
            (stackSize <$> (dropFile (stack 0) >>= dropFile)) `shouldBe` Nothing


-- |
-- Provide a sample file stack of two files, both rendered for 25 x 80.
-- Scroll the top-level file to the given row.
stack :: Int -> FileStack
stack row = FileStack (
          scrollBy row (textFile (Text.unlines (map (Text.pack . ("The line " ++) . show) [1 .. 50 :: Int])))
       :| [ textFile (Text.pack "A first line.\nA second line.") ])


-- |
-- A File with the given text, rendered for 25 x 80.
textFile :: Text.Text -> File
textFile = mkFile (ScreenDimensions 25 80) fInfo


-- |
-- A text with the numbered lines "1" to "100".
numberedText :: Text.Text
numberedText = Text.unlines $ map (Text.pack . show) [1 .. 100 :: Int]


-- |
-- A text whose lines "line 1 abcdefghij" ... "line 100 abcdefghij" wrap into
-- two rows on a screen 10 columns wide.
wrappingText :: Text.Text
wrappingText = Text.unlines [ Text.pack ("line " ++ show n ++ " abcdefghij") | n <- [1 .. 100 :: Int] ]


-- |
-- The row shown at the top of the screen of a File.
firstRow :: File -> Text.Text
firstRow f = case visibleRows f of
    (row : _) -> rowText row
    []        -> Text.empty

-- |
-- A path with long directory names, ending in the file name "myFile.txt".
longPath :: FilePath
longPath = "/home/user/" ++ replicate 60 'd' ++ "/myFile.txt"


-- |
-- A status line without the reverse video and reset sequences (4 characters each).
statusText :: Text.Text -> Text.Text
statusText = Text.drop 4 . Text.dropEnd 4


-- |
-- A status line for the given screen width: the fields on the left,
-- the line numbers at the right end, one column before the screen edge.
padded :: Int -> String -> String -> Text.Text
padded width left right =
    Text.pack (left ++ replicate (width - 1 - length left - length right) ' ' ++ right)


-- |
-- Checks whether string is contained in text.
contains :: String -> Text.Text -> Bool
contains subString haystack = Text.isInfixOf (Text.pack subString) haystack


-- |
-- Provide a FileInfo record for the tests.
fInfo :: FileInfo
fInfo = FileInfo { filePath="myFile.txt"
                 , fileSize=42
                 , fileMTime=Clock.UTCTime{Clock.utctDay=(OD.fromOrdinalDate 2022 111),
                                           Clock.utctDayTime=7200}
                 , fileReadable=True
                 , fileWriteable=False
                 , fileExecutable=False}

