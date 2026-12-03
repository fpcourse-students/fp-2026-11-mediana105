-- | Челлендж. Состояние внешнего мира, окружение и ошибки.
module Level3 where

import Control.Monad (ap)
import MetaUtils
import System.Environment (getArgs)


-- 3.1. SuperMonad для cat.
--
-- Иногда для написания приложения требуется более могущественный язык, в котором
-- есть не только один эффект (e.g. состояние), а сразу куча разных эффектов.
-- Далее в курсе мы разберём способы инкрементального конструирования такого
-- языка из нескольких готовых языков. Однако пока мы можем пойти другим путём
-- и завести одну большую супер-монаду, которая умеет всё, что нужно!
--
-- Для данного типа SuperMonad напишите экземпляры Functor, Applicative и Monad
-- и реализуйте операции ниже. После superThrow оставшиеся действия пропускаются.
-- superLocal меняет окружение только на время вложенного действия.
-- Реализуйте на этом языке cat из задачи 1.4 с теми же аргументами и выводом.
-- Для ручной проверки запустите в GHCi, например:
--   withArgs ["-n", "app/Main.hs"] mainSuperCat

newtype SuperMonad env err a = SuperMonad
  { runSuperMonad :: env -> IO (Either err a)
  }

todoImpl ''Functor ''SuperMonad

todoImpl ''Applicative ''SuperMonad

todoImpl ''Monad ''SuperMonad

liftIO :: IO a -> SuperMonad env err a
liftIO = todo "liftIO"

superAsks :: (env -> a) -> SuperMonad env err a
superAsks = todo "superAsks"

superLocal :: (env -> env') -> SuperMonad env' err a -> SuperMonad env err a
superLocal = todo "superLocal"

superThrow :: err -> SuperMonad env err a
superThrow = todo "superThrow"

mainSuperCat :: IO ()
mainSuperCat = todo "mainSuperCat"
