{-# LANGUAGE NoMonomorphismRestriction #-}
module DetermineTheType where
import Data.List(sort)
import Distribution.Compat.Lens (_1, _2)
--import Exerc1 (x)
--functionC :: Ord a Ord b => a -> b -> Bool
data TisAnInteger =
    TisAn Integer

instance Eq TisAnInteger where
    (==) (TisAn x) (TisAn y) =  x == y 

--2
data TwoIntegers = 
    Two Integer Integer

instance Eq TwoIntegers where
    (==) (Two x y) (Two a b) = (x == a)&&(y == b)

--3
data StringOrInt =
    TisAnInt Int
    | TisAString String

instance Eq StringOrInt where
    (==) (TisAnInt x) (TisAnInt y) = x == y
    (==) (TisAString c) (TisAString v) = c == v
    (==) (TisAnInt x) (TisAString y) = False
    (==) (TisAString x) (TisAnInt y) = False

--4
data Pair a =
    Pair a a 

instance Eq a => Eq (Pair a) where
    (==) (Pair a b) (Pair c d) = (a==c)&&(b==d)&&(a==d)


--7
data EitherOr a b =
    Hello a | Goodbye b 

instance (Eq a, Eq b) => Eq (EitherOr a b) where
    (==) (Hello a) (Hello c) = a == c
    (==) (Goodbye b) (Goodbye d) = b == d
    (==) (Hello a) (Goodbye b) = False 
    (==) (Goodbye b) (Hello a) = False



--(.) :: (a -> b) -> ( c -> a) -> c -> b
    
pipe :: (a -> b) -> (b -> c) -> a -> c
pipe f g = g . f    

pipe' :: x -> (a -> b) -> (b ->c) -> a -> c 
pipe' x f g = g . f 

testCase :: Int -> String 
testCase x = case x == 0 of
    True -> " zero "
    False -> case x `rem` 2 == 0 of
        True -> "even"
        False -> "odd"   

testPattern :: Int -> String
testPattern 0 = "zero"
testPattern x = if x `rem` 2 == 0 then " even " else "odd"
    
testGuard :: Int -> String
testGuard x
    | x == 0 = "zero"
    | x `rem` 2 == 0 = "even"
    | otherwise = "odd"

data DayOfWeek =
    Mon | Tue | Weds | Thu | Fri | Sat | Sun
    deriving (Eq, Ord, Show)

data Mood = 
    Blah | Woot deriving (Eq, Show)
settleDown x = if x == Woot then Blah else x

type Subject = String
type Verb = String
type Object = String
data Sentence =
    Sentence Subject Verb Object
    deriving (Eq, Show)
s1 = Sentence "dogs" "drool" "pl"
s2 = Sentence "Julie" "loves" "dogs"

data Rocks =
    Rocks String deriving (Eq, Show)

data Yeah =
    Yeah Bool deriving (Eq, Show)

data Papu =
    Papu Rocks Yeah
    deriving (Eq, Show)

equalityForall :: Papu -> Papu -> Bool
equalityForall p p' = p == p'

i :: Num a =>  a
i = 1 

f :: RealFrac a => a
f = 1.0

freud :: Int -> Int
freud x = x

myX = 1 :: Int

sigmund :: Int -> Int
sigmund x = myX



jung :: [Int] -> Int
jung xs = head (sort xs)

--young :: Ord a => [a] -> a
--young xs = head (sort xs)

mySort :: [Char] -> [Char]
mySort = sort

--signifier :: [Char] -> Char
--signifier xs = head (mySort xs)

--ch 7
addOneIfOdd n = case odd n of
    True -> f n
    False -> n
    where f = \n -> n + 1

tensDigit :: Integral a => a -> a
tensDigit x = d
        where xLast = x `div` 10
              d   = xLast `mod` 10

tensDigit2 :: Integral a => a -> a 
tensDigit2 x = mod (fst $ divMod x 100) 10

foldBool :: a -> a -> Bool -> a
foldBool x y b =
    case b of 
        True -> x
        False -> y

--ch 8
recursiveAdd :: (Eq a, Num a) => a -> a
recursiveAdd 0 = 0
recursiveAdd x = x + recursiveAdd (x-1)

dumbMult :: Integral a => a -> a -> a
dumbMult x 0 = 0 
dumbMult x 1 = x  
dumbMult x n = x + (dumbMult x (n-1))

--ch9

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (x:_) = Just x

eftBool :: Bool -> Bool -> [Bool]
eftBool True True = [True]
eftBool True False = []
eftBool False True = [False, True] 
eftBool False False = [False]

eftOrd :: Ordering -> Ordering -> [Ordering]
eftOrd LT LT = [LT]
eftOrd LT EQ = [LT, EQ]
eftOrd LT GT = [LT, EQ, GT]
eftOrd EQ EQ = [EQ]
eftOrd EQ GT = [EQ, GT]
eftOrd GT GT = [GT]
eftOrd _ _   = []

eftInt :: Int -> Int -> [Int]
eftInt a b = case compare a  b of
                GT -> [] 
                EQ -> xs ++ [a]
                LT -> xs ++ [a] ++ eftInt(a+1) b
                where xs = []

eftChar :: Char -> Char -> [Char]
eftChar a b = case compare a  b of
                GT -> [] 
                EQ -> xs ++ [a]
                LT -> xs ++ [a] ++ eftChar(succ a) b
                where xs = []

myWords :: [Char] -> [[Char]]
myWords [] = []
myWords x = --t : (takeWhile (/=' ') x) : myWords (takeWhile (/=' ') x)
            let t = dropWhile (==' ') x
            in if t==[] then []
                  else 
                    let word = takeWhile (/=' ') t
                        rest = dropWhile (/=' ') t
                    in word : myWords rest 




