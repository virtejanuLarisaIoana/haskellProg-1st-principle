module Cipher where

import Data.Char
import Data.Time

caesarCipher :: [Char] -> Int -> [Char]
caesarCipher [] _ = []
caesarCipher (x : xs) n = if isUpper x then
    chr (( ord x + n) `mod` 65 `mod` 26 + 65) : caesarCipher xs n 
    else 
        chr (( ord x + n) `mod` 97 `mod` 26 + 97) : caesarCipher xs n 



myOr :: [Bool] -> Bool
myOr [] = False
myOr (x:xs) = 
    if x == True
        then True
    else myOr xs

myAny :: (a -> Bool) -> [a] -> Bool
myAny _ [] = False 
myAny f (x : xs) = f x || myAny f xs 

myElem :: Eq a => a -> [a] -> Bool
myElem _ [] = False
myElem y (x : xs) = if (y == x ) then 
    True
    else 
        myElem y xs 

myReverse :: [a] -> [a]
myReverse [] = []
myReverse (x : xs) = myReverse xs  ++ [x]

squishMap :: (a -> [b]) -> [a] -> [b]
squishMap _ [] = []
squishMap f ( x : xs ) = f x ++ squishMap f xs 

myMaximumBy :: Ord a => (a -> a -> Ordering) -> [a] -> a
myMaximumBy _ (x : []) = x 
myMaximumBy f (x : xs) = 
    case compare x (myMaximumBy f xs) of
        GT -> x
        LT -> myMaximumBy f xs
    

    {-

foldr :: Foldable t => (a -> b -> b) -> b -> t a -> b
const :: a -> b -> a
flip :: (a -> b -> c) -> b -> a -> c
flip (const) :: b -> a -> a 

foldl (^) 2 [1..3]
((2 ^ 1) ^ 2) ^ 3
(2 ^ 2) ^ 3
4 ^ 3
64

foldr (^) 2 [1..3]
(1 ^ (2 ^ (3 ^ 2)))
(1 ^ (2 ^ 9))
1 ^ 512
1
f (ditem, acc) =
foldr :: Foldable t => ((a -> b -> b) -> (b -> (t a -> b)))
filterDbDate :: [DatabaseItem] -> [UTCTime]
filterDbDate items = (((foldr f) []) items)  
    where
        f :: DatabaseItem -> [UTCTime] -> [UTCTime]
        f (DbDate d) acc = d : acc
        f _ acc = acc 
    
!!! Function construction  (?in the the type signature) associates to the right x -> y -> z ~ x -> ( y -> z)
!!! Function aplication operator aka SPACE  (cand nu folosim . ft mai multe functii)

--foldr const 'a' [1..5]
it is:: (Char -> [Int] -> Char) -> Char -> [Int] -> Char 
should be :: ([Int] -> Char -> Char ) -> Char -> Int -> Char

correct: foldr (flip (const)) 'a' [1..5]
'a'


--foldr const 0 [1..5]
(const 1 (const 2( const 3 (const 4 (const 0 5)))))
= const 1(const 2 (const 3 (const 4 0)))
...
...
= const 1 2 = 1

foldl has to evaluate the whole spine before evaluating values, and this makes it
inefficient for long/infinite lists. For this reason we should use
foldl' which forces evaluation => is strict

foldr with  : - O(1) PT ADAUGARE IN LISTA
foldl with ++ -O(n) -----------||--------

-}

data DatabaseItem = DbString String
                    | DbNumber Integer
                    | DbDate UTCTime
                    deriving (Eq, Ord, Show)

theDatabase :: [DatabaseItem]
theDatabase =
    [ DbDate (UTCTime (fromGregorian 1911 5 1) (secondsToDiffTime 34123))
    , DbNumber 9001
    , DbString "Hello, world!"
    , DbDate (UTCTime (fromGregorian 1921 5 1)(secondsToDiffTime 34123))]


--1. Write a function that filters for DbDate values and returns a list
--of the UTCTime values inside them:

filterDbDate :: [DatabaseItem] -> [UTCTime]
filterDbDate  = foldr f [] 
    where 
        f (DbDate d) acc = d : acc
        f _ acc = acc 
    
{-
2. Write a function that filters for DbNumber values and returns a list
of the Integer values inside them
-}

filterDbNumber :: [DatabaseItem] -> [Integer]
filterDbNumber = foldr f [] 
    where 
        f (DbNumber d) acc = d : acc
        f _ acc = acc 

--Write a function that gets the most recent date:

mostRecent :: [DatabaseItem] -> UTCTime
mostRecent = maximum . foldr f [] 
    where 
        f (DbDate d) acc = d : acc
        f _ acc = acc    

sumDb :: [DatabaseItem] -> Integer
sumDb = sum . foldr f [] 
    where 
        f (DbNumber d) acc = d : acc
        f _ acc = acc 

--avg :: Num a => [a] -> a
--avg t = (sum t) / (length t) 

avgDb :: [DatabaseItem] -> Double
avgDb t  = (sum $ foldr f [] t ) / ( fromIntegral (length t) ) 
    where 
        f (DbNumber d) acc = (fromIntegral d) : acc
        f _ acc = acc 

foo = do
    x <- [1..10]
    pure $ x^2


{-
foldr f z xs = foldl (flip f) z (reverse xs)
But only for finite lists!
-}

fibs :: Integer  -> Integer
fibs 1 = 1
fibs 2 = 1
fibs x = fibs (x-1) + fibs (x-2)