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
    describe "paginate" $ do
        -- Consider 2 lines for status line.
        let
            sampleText = Text.pack "line1\nline2\nline3\nline4\nline5\nline6\nline7"
        it "shall create 4 pages for a page length of 2 (screenRows-2)" $
            (length $ paginate ScreenDimensions {screenRows=(2+2), screenColumns=40} fInfo sampleText)
                `shouldBe` 4
        it "shall create 1 page for a page length of 7." $
            (length $ paginate ScreenDimensions {screenRows=(7+2), screenColumns=40} fInfo sampleText)
                `shouldBe` 1
        it "shall create 1 page for a page length of 7 and 5 columns." $
            (length $ paginate ScreenDimensions {screenRows=(7+2), screenColumns=5} fInfo sampleText)
                `shouldBe` 1
        it "shall create 2 pages for a page length of 7 and 4 columns." $
            (length $ paginate ScreenDimensions {screenRows=(7+2), screenColumns=4} fInfo sampleText)
                `shouldBe` 2
        it "shall terminate and put one line per page if the terminal has 2 rows or less." $
            (length $ paginate ScreenDimensions {screenRows=2, screenColumns=40} fInfo sampleText)
                `shouldBe` 7
        it "shall terminate if the terminal has no columns." $
            (length $ paginate ScreenDimensions {screenRows=(7+2), screenColumns=0} fInfo sampleText)
                `shouldBe` 5
        it "shall create 1 page for an empty text." $
            (length $ paginate ScreenDimensions {screenRows=(7+2), screenColumns=40} fInfo Text.empty)
                `shouldBe` 1
        it "shall show the status line on the page of an empty text." $
            (paginate ScreenDimensions {screenRows=(7+2), screenColumns=120} fInfo Text.empty)
                `shouldSatisfy` (\pages -> length pages == 1 && all (contains "page: 1 of 1") pages)
    describe "decodeText" $ do
        it "shall decode valid UTF-8." $
            decodeText (BS.pack [0x63, 0x61, 0x66, 0xC3, 0xA9])
                `shouldBe` Text.pack "caf\233"
        it "shall replace invalid UTF-8 bytes instead of failing." $
            decodeText (BS.pack [0x63, 0x61, 0x66, 0xE9])
                `shouldBe` Text.pack "caf\65533"
    describe "groupsOf" $ do
        it "shall split a list into groups of the given size." $
            groupsOf 2 [1, 2, 3, 4, 5 :: Int] `shouldBe` [[1, 2], [3, 4], [5]]
        it "shall treat a group size below 1 as 1." $
            groupsOf 0 [1, 2, 3 :: Int] `shouldBe` [[1], [2], [3]]
    describe "formatFileInfo" $ do
        -- Consider reverseVideo and resetVideo sequence (4 chars) at start resp. end of text!
        it "shall not truncate statusline if screen is wide enough." $
            (formatFileInfo fInfo 120 1 1) `shouldNotSatisfy`
                (contains "...")
        it "shall truncate statusline if screen is not wide enough." $
            (formatFileInfo fInfo 20 1 1) `shouldSatisfy`
                (contains "...")
        it "shall insert the page and number of pages." $
            (Text.take 7 $ Text.takeEnd (7 + 4) $ formatFileInfo fInfo 120 23 1)
                `shouldBe` (Text.pack "1 of 23")
        it "shall truncate a statusline with wide characters to the screen width." $
            -- strip the reverse video and reset sequences (4 characters each)
            (textWidth $ Text.drop 4 $ Text.dropEnd 4 $
                formatFileInfo fInfo {filePath = replicate 30 '\x65E5'} 40 1 1)
                `shouldSatisfy` (<= 40)
        it "shall contain the file path." $
            (formatFileInfo fInfo 120 23 1) `shouldSatisfy`
                (contains $ filePath fInfo)
        it "shall contain the file size." $
            (formatFileInfo fInfo 120 23 1) `shouldSatisfy`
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
    describe "incCurrentPage" $ do
        it "shall do nothing if page is already last page." $
            (currentPage (incCurrentPage (pagesFile 1 [Text.pack "T1", Text.pack "T2"])))
                `shouldBe` 1
        it "shall increment the page number if page is not already last page." $
            (currentPage (incCurrentPage (pagesFile 0 [Text.pack "T1", Text.pack "T2"])))
                `shouldBe` 1
    describe "decCurrentPage" $ do
        it "shall do nothing if page is already first page." $
            (currentPage (decCurrentPage (pagesFile 0 [Text.pack "T1", Text.pack "T2"])))
                `shouldBe` 0
        it "shall decrement the page number if page is not already first page." $
            (currentPage (decCurrentPage (pagesFile 1 [Text.pack "T1", Text.pack "T2"])))
                `shouldBe` 0
    describe "incPage" $ do
        it "shall increment the page number of the top-level record." $
            (currentPage $ topFile $ incPage (stack 0)) `shouldBe` 1
    describe "decPage" $ do
        it "shall decrement the page number of the top--level record" $
            (currentPage $ topFile $ decPage (stack 2)) `shouldBe` 1
    describe "getText" $ do
        it "shall return the text of the top-level record." $
            (take 1 (getText (stack 0))) `shouldBe` [Text.pack "The first line."]
        it "shall return all lines of the text." $
            (length (getText (stack 0))) `shouldBe` 3
    describe "getPageNumber" $ do
        it "shall return the current page of the top-level record." $
            (getPageNumber (stack 21)) `shouldBe` 21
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
    describe "paginate with tabs" $ do
        it "shall count tabs as spaces up to the next tab stop when wrapping." $
            -- "\tline" takes 12 columns, so each line wraps into 2 rows on a 10 column screen.
            (length $ paginate ScreenDimensions {screenRows=(7+2), screenColumns=10} fInfo
                (Text.unlines (replicate 7 (Text.pack "\tline"))))
                `shouldBe` 2
    describe "repaginate" $ do
        -- 30 rows give 28 text rows per page, 10 rows give 8.
        let onPage n f = f { currentPage = n }
            numbered = mkFile ScreenDimensions {screenRows=30, screenColumns=80} fInfo numberedText
        it "shall keep the top line of the page when the screen gets smaller." $
            topRow (repaginate ScreenDimensions {screenRows=10, screenColumns=80} (onPage 2 numbered))
                `shouldBe` Text.pack "57"
        it "shall show the page containing the old top line when the screen gets larger." $
            topRow (repaginate ScreenDimensions {screenRows=60, screenColumns=80} (onPage 3 numbered))
                `shouldBe` Text.pack "59"
        it "shall not go beyond the last page." $
            currentPage (repaginate ScreenDimensions {screenRows=200, screenColumns=80} (onPage 3 numbered))
                `shouldBe` 0
        it "shall keep the top line when the lines wrap differently." $
            topRow (repaginate ScreenDimensions {screenRows=30, screenColumns=10}
                       (onPage 1 (mkFile ScreenDimensions {screenRows=30, screenColumns=80} fInfo wrappingText)))
                `shouldBe` Text.pack "line 29"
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
            (getText $ addFile (pagesFile 0 [Text.pack "New."]) (stack 0)) `shouldBe` [Text.pack "New."]
        it "shall increase the stack size by one." $
            (stackSize $ addFile (pagesFile 0 [Text.pack "New."]) (stack 0)) `shouldBe` 3
    describe "dropFile" $ do
        it "shall remove the top-level file." $
            (getText <$> dropFile (stack 0)) `shouldBe` Just (map Text.pack ["A first line.", "A second sentence spans", "lines 2 and 3."])
        it "shall return Nothing when dropping the last file." $
            (stackSize <$> (dropFile (stack 0) >>= dropFile)) `shouldBe` Nothing


-- |
-- Provide a sample file stack.
-- Initialize the page number of the top-level record with given value.
stack :: Int -> FileStack
stack page = FileStack (
          pagesFile page [ Text.pack "The first line."
                         , Text.pack "The second sentence spans"
                         , Text.pack "lines 2 and 3."]
       :| [
          pagesFile 2 [ Text.pack "A first line."
                      , Text.pack "A second sentence spans"
                      , Text.pack "lines 2 and 3."]])


-- |
-- A File with the given current page and pre-rendered pages.
-- Its source is empty; use mkFile for files that are paginated from a text.
pagesFile :: Int -> [Text.Text] -> File
pagesFile page pages = File { currentPage = page
                            , text = pages
                            , fileSource = FileSource fInfo Text.empty
                            , renderedFor = ScreenDimensions 25 80 }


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
-- The first row of the current page of a File.
topRow :: File -> Text.Text
topRow f = case Text.lines (text f !! currentPage f) of
    (row : _) -> row
    []        -> Text.empty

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

