module Lib
    ( Calc(..)
    , calc
    ) where

type PosInt = Int

data Calc a = Add a
            | Sub a
   deriving (Eq,Show)


calc :: Num a => [Calc a] -> a -> (a -> a) -> (a -> a) -> a
calc xx init ka ks = aux init xx ka ks
  where aux init [] ka ks = ks (ka init)
        aux init ((Add i):xs) ka ks = aux init xs (\w ->ka(w + i)) ks
        aux init ((Sub i):xs) ka ks = aux init xs ka (\w ->ks(w - i))

