module Addition where

import Test.Hspec
import Test.QuickCheck

main :: IO()
main = hspec $ do
    describe "Addition" $ do
      it "1 + 1 is greater than 1" $ do
       (1 + 1) > 1 `shouldBe` True
      it "2 + 2 is equal to 4" $ do
        2 + 2 `shouldBe` 4
      it "x + 1 is always\
         \ greater than x" $ do
           property $ \x -> x + (1 :: Int) > x
    describe "Multiplication" $ do 
      it "5 times 7 is 35" $ do 
        recursiveMultiplication 5 7 `shouldBe` 35 



sayHello :: IO()
sayHello = putStrLn "hello!"

recursiveMultiplication :: (Eq a, Num a ) => a -> a -> a
recursiveMultiplication x n = go x n 0
  where 
    go x n suma 
      | n == 0 = suma 
      | otherwise = go x (n-1) (suma + x)

trivialInt :: Gen Int 
trivialInt = return 1

--diferent intre sample si sample'

oneThroughThree :: Gen Int
oneThroughThree = elements [1, 2, 2, 2, 3]

genBool :: Gen Bool 
genBool = choose (False, True)

genBool' :: Gen Bool 
genBool' = elements [False, True]

genOrdering :: Gen Ordering
genOrdering = elements[LT, EQ, GT]

genChar :: Gen Char
genChar = elements['a'..'z']

genTuple :: (Arbitrary a, Arbitrary b) => Gen (a, b)
genTuple = do 
  a <- arbitrary
  b <- arbitrary
  return (a, b)

genThreepele :: (Arbitrary a, Arbitrary b, Arbitrary c) => Gen (a, b, c)
genThreepele = do 
  a <- arbitrary
  b <- arbitrary
  c <- arbitrary
  return (a, b, c)

-- equal probability
genMaybe :: Arbitrary a => Gen (Maybe a)
genMaybe = do
  a <- arbitrary
  elements [Nothing, Just a]


--changed probability  frequency for more justs
genMaybe' :: Arbitrary a => Gen (Maybe a)
genMaybe' = do
  a <- arbitrary
  frequency [ (1, return Nothing)
            , (3, return (Just a))]

-- frequency :: [(Int, Gen a)] -> Gen a       

prop_additionGreater :: Int -> Bool
prop_additionGreater x = x + 1 > x

runQc :: IO ()
runQc = quickCheck prop_additionGreater