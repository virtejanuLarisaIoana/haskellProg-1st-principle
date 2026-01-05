module Exerc1 where 

isPalindrome :: (Eq a) => [a] -> Bool
isPalindrome x = if x == reverse x then True else False 

myAbs :: Integer -> Integer
myAbs x = if x < 0 then - x else x 

f :: (a, b) -> (c, d) -> ((b, d), (a, c))
f t1 t2 = ((snd t1, snd t2), (fst t1, fst t2))

x :: Int -> Int -> Int 
x = (+)

f1 :: String -> Int 
f1 s = w `x` 1
    where w = length s

f2 :: a -> a
f2 x = x

f3 :: (a, b) -> a 
f3 t1 = fst t1

f5 :: a -> b -> b
f5 a1 b1 = b1 