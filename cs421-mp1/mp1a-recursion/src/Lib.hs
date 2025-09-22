--- Getting Started
--- ===============

--- Relevant Files
--- --------------

module Lib where

-- This line imports the Prelude module without certain functions
import Prelude hiding ( take, drop, reverse
                      , zip, zipWith
                      , map, foldl, foldr
                      , iterate, repeat
                      , replicate, cycle
                      , (++)
                      )
-- When you are allowed to use builtin functions Prepend them with "P."
-- for example `P.take`
import qualified Prelude as P

--- Problems
--- ========

--- Recursion
--- ---------

--- ### mytake

-- don't forget to put the type declaration or you will lose points!
mytake :: Int -> [a] -> [a]
mytake 0 (x:xs) = []
mytake y [] = []
mytake 1 (x:xs) = x : []
mytake y (x:xs) = 
    if y < 0 then []
    else x : (mytake (y - 1) xs)

--- ### mydrop

-- don't forget to put the type declaration or you will lose points!
mydrop :: Int -> [a] -> [a]
mydrop 0 (x:xs) = (x:xs)
mydrop y [] = []
mydrop y (x:xs) =
    if y < 0 then (x:xs)
    else mydrop (y - 1) xs

--- ### rev

-- don't forget to put the type declaration or you will lose points!
rev :: [a] -> [a]
rev [] = []
rev (x:[]) = (x:[])
rev (x:xs) = (last xs) : (rev (x:(init xs)))

--- ### app

-- don't forget to put the type declaration or you will lose points!
app :: [a] -> [a] -> [a]
app [] [] = []
app [] (y:ys) = (y:ys)
app (x:xs) [] = (x:xs)
app (x:xs) (y:ys) = x : (app (xs) (y:ys))

--- ### inclist

-- don't forget to put the type declaration or you will lose points!
inclist :: Num a => [a] -> [a]
inclist [] = []
inclist (x:xs) = x + 1 : (inclist xs)

--- ### sumlist

-- don't forget to put the type declaration or you will lose points!
sumlist :: Num a => [a] -> a
sumlist [] = 0
sumlist (x:[]) = x
sumlist (x:xs) = x + sumlist xs

--- ### myzip

-- don't forget to put the type declaration or you will lose points!
myzip :: [a] -> [b] -> [(a,b)]
myzip [] [] = []
myzip [] (y:ys) = []
myzip (x:xs) [] = []
myzip (x:xs) (y:ys) = (x,y) : (myzip xs ys)

--- ### addpairs

-- don't forget to put the type declaration or you will lose points!
addpairs :: (Num a) => [a] -> [a] -> [a]
addpairs [] [] = []
addpairs [] (y:ys) = []
addpairs (x:xs) [] = []
addpairs (x:xs) (y:ys) = (x + y) : (addpairs xs ys)

--- ### ones

-- don't forget to put the type declaration or you will lose points!
ones :: [Integer]
ones = 1 : ones

--- ### nats

-- don't forget to put the type declaration or you will lose points!
nats :: [Integer]
nats = [0..]
--- ### fib

-- don't forget to put the type declaration or you will lose points!
fib :: [Integer]
fib = 0 : xs
    where xs = 1 : addpairs fib xs

--- Set Theory
--- ----------

--- ### add

-- don't forget to put the type declaration or you will lose points!
add :: Ord a => a -> [a] -> [a]
add a [] = a:[]
add a (x:xs) = 
    if a > x then x : (add a xs)
    else if a == x then x:xs
    else a : (x : xs)

--- ### union

-- don't forget to put the type declaration or you will lose points!
union :: Ord a => [a] -> [a] -> [a]
union [] [] = []
union (x:xs) [] = (x:xs)
union [] (y:ys) = (y:ys)
union (x:xs) (y:ys) = 
    if x < y then x : (union xs (y:ys))
    else if x == y then x : (union xs ys)
    else y : (union (x:xs) ys)

--- ### intersect

-- don't forget to put the type declaration or you will lose points!
intersect :: Ord a => [a] -> [a] -> [a]
intersect [] [] = []
intersect [] (y:ys) = []
intersect (x:xs) [] = []
intersect (x:xs) (y:ys) = 
    if x == y then x : (intersect xs ys) 
    else if x < y then intersect xs (y:ys)
    else intersect (x:xs) ys

--- ### powerset

-- don't forget to put the type declaration or you will lose points!
powerset :: Ord a => [a] -> [[a]]
powerset [] = [[]]
-- powerset (x:[]) = [[], [x]]
powerset (x:xs) = union [x:myset | myset <- powerset xs] (powerset xs)
--         add x xs
    -- need each individual value and each combination
    -- add each value in xs to a in a list

--- Higher Order Functions
--- ----------------------

--- ### inclist'

-- don't forget to put the type declaration or you will lose points!
inclist' :: Num a => [a] -> [a]
inclist' [] = []
inclist' (x:[]) = (x + 1):[]
inclist' (x:xs) = [ a + 1 | a <- (x:xs) ]
-- inclist' (x:xs) = x + 1 : next
--     where if xs == [] then next = []
--     else next = (head xs + 1) : next

--- ### sumlist'

-- don't forget to put the type declaration or you will lose points!
sumlist' :: (Num a) => [a] -> a
sumlist' [] = 0
sumlist' (x:xs) = sum (x:xs)
