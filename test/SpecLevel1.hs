module SpecLevel1 where

import Data.Set (Set)
import Data.Set qualified as Set
import Generic.Random
import Level1
import Test.Cat (catTests)
import Test.Prelude

tests :: NamedTests
tests = nameTests 1
  [ TestList
      [ TestCase $ assertEqual "результат первого шага и окружение второго"
          readerExample predictedReader
      , TestCase $ assertEqual "результат второго шага и журнал обоих шагов"
          writerExample predictedWriter
      , propertyToTest "развёртка State для любого начального значения" $ \n ->
          stateByHand n === stateExample n
      ]
  , freeVarsTests freeVarsReader
  , freeVarsTests freeVarsWriter
  , TestList (catTests mainCat)
  ]

freeVarsTests :: (forall a. Ord a => Lam a -> Set a) -> Test
freeVarsTests f = TestList
  [ TestCase $ assertEqual "связывание действует только внутри λ" (Set.singleton 'x') $
      f (App (Lam 'x' (Var 'x')) (Var 'x'))
  , TestCase $ assertEqual "вложенные λ с одинаковым именем" (Set.singleton 'y') $
      f (Lam 'x' (App (Var 'y') (Lam 'x' (Var 'x'))))
  , propertyToTest "свободные переменные" (validateFreeVars f)
  ]

deriving stock instance Generic (Lam a)
instance Arbitrary a => Arbitrary (Lam a) where
  arbitrary = genericArbitraryRec uniform `withBaseCase` (Var <$> arbitrary)

validateFreeVars :: (Lam (Small Int) -> Set (Small Int)) -> Property
validateFreeVars f = property $ \lam -> f lam === f' (pure False) lam mempty
  where
    f' :: Ord b => (b -> Bool) -> Lam b -> Set b -> Set b
    f' b (Var a) = if b a then id else (<>) (Set.singleton a)
    f' b (App m n) = f' b m . f' b n
    f' b (Lam a m) = f' (\x -> x == a || b x) m
