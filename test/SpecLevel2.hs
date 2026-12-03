module SpecLevel2 where

import Control.SimpleMonad
import Data.Functor ((<&>))
import Data.IORef
import Level2
import System.Random (mkStdGen, uniform)
import Test.Prelude

tests :: NamedTests
tests = nameTests 2
  [ testResult
  , testLocal
  , testListen
  , testFibIO
  , testRandom
  ]

testLocal :: Test
testLocal = TestCase $ assertEqual "local возвращает своё окружение на каждом уровне"
  ((21, 7, 5), 5) $ flip runState (5 :: Int) do
    (inner, middle) <- stateLocal (+ 2) do
      inner <- stateLocal (* 3) get
      middle <- get
      pure (inner, middle)
    outer <- get
    pure (inner, middle, outer)

testListen :: Test
testListen = TestCase $ assertEqual "listen выделяет свой участок журнала"
  ((42, "BC"), "ABCD") $ flip runState "A" do
    heard <- stateListen do
      stateTell "B"
      stateTell "C"
      pure (42 :: Int)
    stateTell "D"
    pure heard

testRandom :: Test
testRandom = TestList
  [ propertyToTest "nextInt передаёт новое состояние" $ \seed ->
      runMonadRandom nextInt seed === uniform (mkStdGen seed)
  , propertyToTest "два числа из одной последовательности" $ \seed ->
      let (a, gen1) = uniform (mkStdGen seed) in
      let (b, gen2) = uniform gen1 in
      runMonadRandom drawPair seed === ((a, b), gen2)
  ]

testFibIO :: Test
testFibIO = TestList
  [ TestCase $ assertEqual "whileM_ завершается на первом шаге, когда надо, "
      (Just ())
      (whileM_ (Just False) Nothing)
  , TestCase $ assertEqual "whileM_ выполняет код в цикле, "
      1
      (execState (whileM_ (get <&> (<= 0)) (modify (+ 1))) (-3))
  , TestCase $ do
      ref <- newIORef 5
      decrementIORef ref
      v' <- readIORef ref
      assertEqual "decrementIORef работает" 4 v'
  , TestCase $ do
      fibs <- mapM fibIO [0 .. 15]
      let trueFibs = [0, 1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377, 610]
      assertEqual "fib считает числа Фибоначчи" trueFibs fibs
  ]

testResult :: Test
testResult = TestList
  [ TestCase $ assertEqual "первая ошибка останавливает цепочку" (Err "первая" :: Res String Int) $
      Err "первая" >>= const (Err "вторая")
  , TestCase $ assertEqual "следующий шаг получает значение Ok" (Ok 5 :: Res String Int) $
      Ok 4 >>= (Ok . (+ 1))
  , lawsToTest $ monadLaws $ Proxy @(Res Double)
  ]

deriving stock instance Generic (Res e a)
instance (Arbitrary a, Arbitrary e) => Arbitrary (Res e a) where
  arbitrary = oneof [Err <$> arbitrary, Ok <$> arbitrary]
  shrink = genericShrink
