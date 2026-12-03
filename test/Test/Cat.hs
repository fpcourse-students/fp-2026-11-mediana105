module Test.Cat (catTests) where

import Control.Exception (bracket, bracket_)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (withArgs)
import System.IO
import Test.Prelude (Test (..), assertEqual)

catTests :: IO () -> [Test]
catTests action =
  [ fromStdin "stdin без завершающего перевода строки" [] sample sample
  , fromStdin "нумерация пустой и последней строки" ["-n"] sample numbered
  , fromStdin "пустой stdin" [] "" ""
  , fromStdin "пустой stdin с нумерацией" ["-n"] "" ""
  , fromFile "файл без ключей" pure sample sample
  , fromFile "ключ перед именем файла" (\p -> ["-n", p]) sample numbered
  , fromFile "ключ после имени файла" (\p -> [p, "-n"]) "x\n" "\t1\tx\n"
  ]
  where
    sample = "first\n\nlast"
    numbered = "\t1\tfirst\n\t2\t\n\t3\tlast\n"
    fromStdin label args input expected =
      TestLabel label $ TestCase $ check label args input expected
    fromFile label args contents expected = TestLabel label $ TestCase $
      withScratchFile $ \path file -> do
        hPutStr file contents
        hClose file
        check label (args path) "stdin must be ignored" expected
    check label args input expected =
      withScratchFile $ \_ source -> withScratchFile $ \_ output -> do
        hPutStr source input
        hSeek source AbsoluteSeek 0
        redirect stdin source $ redirect stdout output $ withArgs args action
        hSeek output AbsoluteSeek 0
        actual <- hGetContents' output
        assertEqual label expected actual

-- Restore the original handle even when a student's todo or exception interrupts cat.
redirect :: Handle -> Handle -> IO a -> IO a
redirect target replacement action =
  bracket (hDuplicate target) hClose $ \saved ->
    bracket_ (hDuplicateTo replacement target) (hDuplicateTo saved target) action

withScratchFile :: (FilePath -> Handle -> IO a) -> IO a
withScratchFile action = do
  dir <- getTemporaryDirectory
  bracket (openTempFile dir "hw11-cat") cleanup (uncurry action)
  where
    cleanup (path, handle) = hClose handle >> removeFile path
