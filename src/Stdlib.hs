{-# LANGUAGE LambdaCase #-}
module Stdlib where

import           Types

import qualified Data.Map as M
import           Control.Monad.Trans.Either
import           Control.Monad.Trans

predefined :: M.Map String Fun
predefined = M.fromList [
    ("+", operators "+"),
    ("-", operators "-"),
    ("*", operators "*"),
    ("/", operators "/"),
    ("<", comparison "<"),
    (">", comparison ">"),
    ("=", equals),
    ("car", stdcar),
    ("cons", cons),
    ("cdr", stdcdr),
    ("negate", Stdlib.negate),
    ("print", Unary $ \a -> liftIO (print a) >> pure a)
    ]

operators :: String -> Fun
operators s = Binary $ case s of
  "+" -> fn (+)
  "-" -> fn (-)
  "*" -> fn (*)
  "/" -> fn div
  where fn f (Num a) (Num b) = pure (Num (f a b))
        fn f a b             = left "Can apply only with numbers."

comparison :: String -> Fun
comparison s = Binary $ case s of
  "<" -> fn (<)
  ">" -> fn (>)
  where fn f (Num a) (Num b) = pure (if (f a b) then Str "t" else Nil)
        fn f a b             = left $ "Can apply only with numbers. -> " ++ show a ++ " " ++ show b

equals :: Fun
equals = Binary $ \a b -> pure $ if a == b then Str "t" else Nil

stdcar :: Fun
stdcar = Unary $ \case Cons a _ -> pure a
                       Nil -> pure Nil
                       a -> left $ "car function expects a cons cell or nil as argument -> " ++ show a

stdcdr :: Fun
stdcdr = Unary $ \case Cons _ a  -> pure a
                       Nil -> pure Nil
                       _ -> left "cdr function expects a cons cell or nil as argument"

car :: Atom -> Atom
car (Cons a _) = a

cdr :: Atom -> Atom
cdr (Cons _ a) = a

cons :: Fun
cons = Binary $ \a b -> pure (Cons a b)

negate :: Fun
negate = Unary $ \case Num a -> pure (Num (-a)); _ -> left "Negate function expects a number as argument"

consLen :: Atom -> Int
consLen (Cons _ Nil) = 1
consLen (Cons _ b) = 1 + consLen b
consLen Nil = 0
consLen _ = undefined

consZip :: Atom -> Atom -> Atom
consZip (Cons a as) (Cons b bs) = Cons (Cons a b) (consZip as bs)
consZip Nil _ = Nil
consZip _ Nil = Nil

listToCons :: [Atom] -> Atom
listToCons b = foldr Cons Nil b

consToList :: Atom -> [Atom]
consToList Nil = []
consToList (Cons a b) = a:consToList b
