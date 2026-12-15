{-# OPTIONS_GHC -Wno-unused-do-bind #-}

-- | Трансформеры монад.
module Level1 where

import Control.Monad (ap, foldM, when)
import Control.Monad.Except
import Control.Monad.State.Strict
import Control.Monad.Trans.Class
import Data.Functor.Identity
import System.Environment (getArgs)
import Text.Read (readMaybe)


-- 1.1. Полный результат вычисления.
--
-- Запишите значение runState (runExceptT checkpoint) 0.
-- Что успело произойти со счётчиком к моменту возврата?

checkpoint :: ExceptT String (State Int) ()
checkpoint = do
  modify (+ 2)
  throwError "stop"
  modify (+ 10)

prediction :: (Either String (), Int)
prediction = (Left "stop", 2)


-- 1.2. Сумма дерева с ограничением.
--
-- Обходите дерево в глубину: сначала сама вершина, затем левое и правое
-- поддеревья. Leaf тоже считается посещением, его вклад в сумму равен нулю.
-- Посчитав (limit + 1)-е посещение, сразу верните TooBigTreeError.
-- Можно считать, что limit >= 0.
--
-- Укажите в сигнатуре sumTree необходимые ограничения и напишите обход.
-- В sumTreeDelimited допишите запуск вычисления со счётчиком 0.
-- Даже при ошибке вызывающий код получает число состоявшихся посещений.
--
-- Подсказка: действие visit может считать посещение и проверять лимит.
-- Вызывайте его при входе в вершину, до разбора Leaf или Node.
--
-- sumTreeDelimited 3 (Node Leaf 7 Leaf) ~> (Right 7, 3)
-- sumTreeDelimited 1 (Node Leaf 7 Leaf) ~> (Left TooBigTreeError, 2)

data TooBigTreeError = TooBigTreeError
  deriving (Eq, Show)

data Tree a = Leaf | Node (Tree a) a (Tree a)
  deriving (Eq, Show)

sumTree :: (MonadState Int m, MonadError TooBigTreeError m) => Int -> Tree Integer -> m Integer
sumTree limit tree = do
  modify' (+ 1)
  count <- get
  when (count > limit) (throwError TooBigTreeError)
  case tree of
    Leaf -> pure 0
    Node left x right -> do
      l <- sumTree limit left
      r <- sumTree limit right
      pure (x + l + r)

sumTreeDelimited :: Int -> Tree Integer -> (Either TooBigTreeError Integer, Int)
sumTreeDelimited limit tree = run (sumTree limit tree)
  where
    run :: ExceptT TooBigTreeError (State Int) a -> (Either TooBigTreeError a, Int)
    run action = runState (runExceptT action) 0


-- 1.3. Слой ошибок.
--
-- EitherT e m a описывает действие m, которое возвращает ошибку или результат.
-- При m = Identity остаётся обычный Either. Реализуйте экземпляры Monad,
-- MonadTrans и MonadError. После ошибки (>>=) пропускает продолжение.
-- lift передаёт результат внутреннего действия как успешное значение.
-- catchError вызывает обработчик только при ошибке.

newtype EitherT e m a = EitherT { runEitherT :: m (Either e a) }
  deriving stock Functor

toT :: Either e a -> EitherT e Identity a
toT = EitherT . Identity

fromT :: EitherT e Identity a -> Either e a
fromT = runIdentity . runEitherT

instance Monad m => Applicative (EitherT e m) where
  pure = EitherT . pure . Right
  (<*>) = ap

instance Monad m => Monad (EitherT e m) where
  EitherT action >>= k = EitherT do
    result <- action
    case result of
      Left err -> pure (Left err)
      Right x -> runEitherT (k x)

instance MonadTrans (EitherT e) where
  lift action = EitherT (Right <$> action)

instance Monad m => MonadError e (EitherT e m) where
  throwError = EitherT . pure . Left
  catchError (EitherT action) handler = EitherT do
    result <- action
    case result of
      Left err -> runEitherT (handler err)
      Right x -> pure (Right x)


-- 1.4. Калькулятор.
--
-- Реализуйте тупой дружелюбный калькулятор для командной строки.
-- Он поддерживает только деление, но имеет очень наглядные сообщения об ошибках.
--
-- Допишите mainCalc, используя свой EitherT из 1.3. Поднимите getArgs,
-- разберите все аргументы, затем разделите первое число на остальные слева
-- направо. Для деления дана safeDiv. Перехватите ошибку деления и добавьте
-- к сообщению префикс "Eval error: ". Ошибки ввода возвращайте как есть.
-- make run ARGS="30 5 2"  ~> 3
-- make run ARGS="30 0"    ~> Eval error: Division by zero!
-- make run ARGS="30 bad"  ~> Input error: bad is invalid number

mainCalc :: IO (Either String Int)
mainCalc = runEitherT do
  args <- lift getArgs
  (n, divisors) <- readOperands args
  foldM safeDiv n divisors `catchError` \err ->
    throwError ("Eval error: " <> err)

readOperands :: MonadError String m => [String] -> m (Int, [Int])
readOperands = \case
  [] -> throwError "Input error: at least one number expected"
  x : xs -> (,) <$> number x <*> traverse number xs
  where
    number x = case readMaybe x of
      Just n -> pure n
      Nothing -> throwError ("Input error: " <> x <> " is invalid number")

safeDiv :: MonadError String m => Int -> Int -> m Int
safeDiv n d = do
  when (d == 0) (throwError "Division by zero!")
  pure (n `div` d)
