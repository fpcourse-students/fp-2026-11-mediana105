-- | Область видимости для @make repl@: GHCi открывает этот модуль, а вместе
-- с ним всё, что импортировано сюда, то есть все уровни домашки сразу.
-- Редактировать не нужно; одноимённые функции разных уровней различайте
-- квалификацией: @Level1.f@, @Level2.f@.
module Repl () where

import Control.SimpleMonad
import Control.Examples
import Level1
import Level2
import Level3
import System.Environment (withArgs)
