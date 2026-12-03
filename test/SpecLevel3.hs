module SpecLevel3 where

import Data.IORef
import Level3
import Test.Cat (catTests)
import Test.Prelude

tests :: NamedTests
tests = nameTests 3 [testSuperMonad]

testSuperMonad :: Test
testSuperMonad = TestList
  [ TestCase do
      result <- runSuperMonad ((+) <$> superAsks length <*> pure 2) "abc"
      assertEqual "fmap и <*> передают результаты обоих действий" (Right 5 :: Either String Int) result
  , TestCase do
      calls <- newIORef (0 :: Int)
      result <- runSuperMonad (superThrow "stop" <*> liftIO (modifyIORef' calls (+ 1))) ()
      assertEqual "ошибка слева от <*> сохраняется" (Left "stop" :: Either String ()) result
      readIORef calls >>= assertEqual "действие справа от <*> пропускается" 0
  , TestCase do
      result <- flip runSuperMonad "ab" do
        inside <- superLocal length (superAsks (+ 1))
        outside <- superAsks id
        pure (inside, outside)
      assertEqual "окружение до и после superLocal" (Right (3, "ab") :: Either String (Int, String)) result
  , TestCase do
      calls <- newIORef (0 :: Int)
      result <- flip runSuperMonad () do
        liftIO (modifyIORef' calls (+ 1))
        _ <- superThrow "stop"
        liftIO (modifyIORef' calls (+ 1))
      assertEqual "ошибка передаётся наружу" (Left "stop") result
      readIORef calls >>= assertEqual "действие после ошибки пропускается" 1
  , TestList (catTests mainSuperCat)
  ]
