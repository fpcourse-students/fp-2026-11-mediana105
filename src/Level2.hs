-- | Упражнения с состоянием и вводом-выводом.
module Level2 where

import Control.SimpleMonad
import Data.Bool (bool)
import Data.Functor ((<&>))
import Data.IORef
import MetaUtils
import System.Random (StdGen, mkStdGen, uniform)


-- 2.1. Первая ошибка.
--
-- Допишите экземпляр Monad для вычислений с ошибкой.
-- При Err сохраните первую ошибку. При Ok продолжите с полученным значением.

data Res e a = Err e | Ok a
  deriving (Show, Eq, Functor)

instance Applicative (Res e) where
  pure = Ok
  functions <*> value = case functions of
    Err e -> Err e
    Ok f -> fmap f value

todoImpl ''Monad ''Res


-- 2.2. Локальное окружение через State.
--
-- Реализуйте local с помощью State. Вложенная программа начинается
-- с изменённым окружением; после её завершения продолжение должно видеть
-- прежнее окружение. Верните результат вложенной программы.

type StateReader e a = State e a

stateLocal :: (e -> e) -> StateReader e a -> StateReader e a
stateLocal = todo "stateLocal"


-- 2.3. Журнал вложенного действия.
--
-- Выход Writer хранится в ячейке State. Операция stateTell добавляет
-- запись к журналу. Реализуйте stateListen: верните результат вложенного
-- действия и только его записи. Во внешнем журнале должны сохраниться
-- все записи в исходном порядке. Моноид может быть некоммутативным.

type StateWriter w a = State w a

stateTell :: Monoid w => w -> StateWriter w ()
stateTell entry = modify (<> entry)

stateListen :: Monoid w => StateWriter w a -> StateWriter w (a, w)
stateListen = todo "stateListen"


-- 2.4. Числа Фибоначчи через IORef.
--
-- Дан код на Си:
--   int fib(int n) {
--       int prev = 0;
--       int curr = 1;
--       while (n > 0) {
--           int tmp = prev + curr;
--           prev = curr;
--           curr = tmp;
--           --n;
--       }
--       return prev;
--   }
-- Хотим его оттранслировать в Haskell напрямую. Для этого воспользуемся `IORef`.

-- Функция, которая выполняет указанное вычисление до тех пор, пока условие не
-- перестанет быть истинным.
whileM_
  :: Monad m
  => m Bool -- Вычисление, возвращающее условие цикла.
  -> m a    -- Тело цикла.
  -> m ()   -- Эффекты вычисления.
whileM_ = todo "whileM_"

-- Функция, которая уменьшает значение в заданной ячейке памяти на единицу.
decrementIORef :: Num n => IORef n -> IO ()
decrementIORef = todo "decrementIORef"

-- Функция, вычисляющая n-ое число Фибоначчи с использованием `IORef`.
fibIO :: Int -> IO Integer
fibIO = todo "fibIO"


-- 2.5. Два шага генератора.
--
-- Генератор StdGen неизменяем. uniform g возвращает число и новый
-- генератор. Что произойдёт, если дважды передать один и тот же g?
-- Реализуйте nextInt и получите два последовательных числа в drawPair.
-- Оба числа должны принадлежать одной последовательности с данным зерном.

newtype MonadRandom a = MonadRandom (State StdGen a)
  deriving newtype (Functor, Applicative, Monad)

runMonadRandom :: MonadRandom a -> Int -> (a, StdGen)
runMonadRandom (MonadRandom action) seed = runState action (mkStdGen seed)

nextInt :: MonadRandom Int
nextInt = todo "nextInt"

drawPair :: MonadRandom (Int, Int)
drawPair = todo "drawPair"
