{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
module Arbitrary where 

import  Data.Monoid as DM 
import Test.QuickCheck 
import GHC.IO.Handle.Types (Handle__)
import GHC.Exception (SrcLoc)
import Data.Kind(Type)
import Data.List (elemIndex)





-- trivialGen :: Gen Trivial 
-- trivialGen = return Trivial

-- instance Arbitrary Trivial where 
--     arbitrary = trivialGen 


-- data Identity a = Identity a
--     deriving (Eq, Show)

-- identityGen :: Arbitrary a => Gen (Identity a)
-- identityGen = do
--     a <- arbitrary
--     return (Identity a)

-- instance Arbitrary a => Arbitrary (Identity a) where
--     arbitrary = identityGen

-- identityGenInt :: Gen (Identity Int)
-- identityGenInt = identityGen

-- data Sum a b = First a | Second b 
--     deriving (Eq, Show)

-- sumGenEqual :: Gen a -> Gen b -> Gen (Sum a b)
-- sumGenEqual genA genB = do
--     a <- genA
--     b <- genB
--     oneof [return $ First a, return $ Second b]


-- genEven :: Gen Integer
-- genEven = (*2) <$> arbitrary

-- genOdd :: Gen Integer
-- genOdd = (\x -> 2 * x + 1) <$> arbitrary

-- genEvenOdd :: Gen (Sum Integer Integer)
-- genEvenOdd = sumGenEqual genEven genOdd


-- sumGenEqualArbitrary :: (Arbitrary a, Arbitrary b) => Gen (Sum a b)
-- sumGenEqualArbitrary = sumGenEqual arbitrary arbitrary

-- sumGenCharInt :: Gen (Sum Char Int)
-- sumGenCharInt = sumGenEqualArbitrary


-- sumGenFirstPls :: (Arbitrary a, Arbitrary b) => Gen (Sum a b)
-- sumGenFirstPls = do
--     a <- arbitrary
--     b <- arbitrary 
--     frequency[(10, return $ First a), (2, return $ Second b)]



-- sumGenCharIntFirst :: Gen (Sum Char Int)
-- sumGenCharIntFirst = sumGenFirstPls

-- main :: IO ()
-- main = do
--     sample trivialGen 


-- monoidProp :: (Eq m, Monoid m, Show m) => Gen m -> Property
-- monoidProp gen = forAll (vectorOf 3 gen) (\l ->
--     let 
--         (a : b : c : []) = l
--         associativity = (a `mappend` b) `mappend` c == a `mappend` (b `mappend` c)
--         identityR = a `mappend` mempty == a
--         identityL = mempty `mappend` a == a
--     in
--         associativity && identityL && identityR    
--     )

-- Sum a: is monoid iff a is a num
-- Product a

newtype WhoopsActuallyProduct a = Whoops (DM.Sum a)
    deriving stock (Eq, Show)
    deriving newtype (Semigroup, Monoid)

two :: WhoopsActuallyProduct Integer
two = Whoops (DM.Sum 2)
three :: WhoopsActuallyProduct Integer
three = Whoops (DM.Sum 3)

foo :: WhoopsActuallyProduct Integer
foo = two <> three 

bar :: WhoopsActuallyProduct Integer
bar = two `mappend` three

qux :: WhoopsActuallyProduct Integer
qux = two <> mempty

fucksalt :: WhoopsActuallyProduct Integer
fucksalt = two `mappend` mempty

fool :: Any
fool = Any { getAny = True } <> Any { getAny = False } <> Any { getAny = True }

barl :: All
barl = All { getAll = True } <> All { getAll = False } <> All { getAll = True }


mbf = First Nothing <> First Nothing <> First (Just 1) <> First (Just 2) <> First Nothing <> First Nothing

mbl = Last Nothing <> Last Nothing <> Last (Just 1) <> Last (Just 2) <> Last Nothing <> Last Nothing


-- First something <> First Nothing == First something
-- First Nothing <> First something == First something

class Foo a where 
    method1 :: a -> a -> a

    data1 :: a
 
    data2 :: a
    data2 = method1 data1 data1

{-
data MyRecord = MyRecord {field1 :: MyOtherRecord, field2 :: Bool, field3 :: Maybe Int}

data MyOtherRecord = MyOtherRecord {whatever1 :: [ MyOtherOtherRecord ], myOtherField2 :: Either Int String}

data MyOtherOhterRecord = Foo {a :: Int, b :: Int}



foo = MyRecord 
{ field1 = MyOtherRecord { whatever1 = Foo 3,
                           myOtherField = Either 0 "blah"}
, field2 = False
, field3 = Just 1                         
}


foo {field1 = foo.field1 { whatever1 = Foo 4}}

get (field1L . whatever1L . fooL) foo 

-}    

data Trivial = Trivial 
    deriving(Eq, Show)

instance Semigroup Trivial where 
    Trivial <> Trivial = Trivial

instance Arbitrary Trivial where 
    arbitrary = return Trivial 

semigroupAssoc :: (Eq m, Semigroup m) => m -> m -> m -> Bool 
semigroupAssoc a b c = (a <> (b <> c)) == ((a <> b) <> c)

type TrivialAssoc = Trivial -> Trivial -> Trivial -> Bool
{-
main :: IO()
main = quickCheck (semigroupAssoc :: TrivialAssoc)
-}
--2
newtype Identity a = Identity a 

instance Semigroup a => Semigroup (Identity a) where 
    (Identity a) <> (Identity a') = Identity $ a <> a'

--3
data Two a b = Two a b 


instance (Semigroup a , Semigroup b) => Semigroup (Two a b) where
    (Two a b) <> (Two c d) = Two  (a <> c) (b <> d)

instance (Monoid a, Monoid b) => Monoid (Two a b) where
    mempty = Two mempty mempty
    mappend = (<>)


--4 
data Three  a b c = Three a b c 

instance (Semigroup a, Semigroup b, Semigroup c) => Semigroup (Three a b c ) where 
    (Three a b c ) <> (Three a' b' c' ) = Three (a <> a') (b <> b') (c <> c')

--6  
newtype BoolConj = BoolConj Bool 

instance Semigroup BoolConj where
    BoolConj a <> BoolConj b = BoolConj $ a && b

instance Monoid BoolConj where
    mempty = BoolConj True

    
--8 
data Or a b = Fst a | Snd b 


instance (Semigroup a, Semigroup b) => Semigroup (Or a b) where 
    (<>) :: (Semigroup a, Semigroup b) => Or a b -> Or a b -> Or a b
    Fst _ <> b =  b
    Snd a <> _ = Snd a 


-- 9
newtype Combine a b =  Combine {unCombine :: (a -> b)}

instance (Semigroup f, Semigroup g) => Semigroup (Combine f g) where
    Combine f <> Combine g =  Combine $ f <> g 

instance (Monoid f, Monoid g) => Monoid (Combine f g) where 
    mempty = Combine $ \a -> mempty

newtype Mem s a = Mem { runMem :: s -> (a, s)}

instance Semigroup a => Semigroup (Mem s a) where
    Mem f <> Mem g = Mem $ \s ->
        let 
            (a1, s1) :: (a,s) = f s 
            (a2, s2) :: (a, s) = g s1
           -- infinte more options  
        in 
            (a1 <> a2, s2)


instance Monoid a => Monoid (Mem s a) where
    mempty = Mem $ \s -> (mempty, s) 

f' = Mem $ \s -> ("hi", s + 1)
main = do
    let 
        rmzero = runMem mempty 0
        rmleft = runMem (f' <> mempty) 0
        rmright = runMem (mempty <> f') 0
    print $ rmleft
    print $ rmright
    print $ (rmzero :: (String, Int))
    print $ rmleft == runMem f' 0
    print $ rmright == runMem f' 0



--Functors
{-
(.) :: (b -> c) -> (a -> b) -> a -> c

fmap :: Functor f => (m -> n) -> f m -> f n
fmap :: Functor g => (x -> y) -> g x -> g y

=> 
fmap f. fmap g = 

-}
a = fmap (+1) $ read "[1]" :: [Int]
c = fmap (*2) (\x -> x - 2)

e :: IO Integer
e = let 
        ioi :: IO Integer
        ioi = readIO "1" 
        
        changed :: IO Integer
        -- changed = fmap read (fmap ("123"++) (fmap show ioi))
        changed = fmap (read . ("123" ++) . show) ioi 
    in fmap (*3) changed

data Possibly a = LolNope | Yeppers a 
    deriving (Eq, Show)

instance Functor Possibly where 
    fmap f (Yeppers a1) =  Yeppers (f a1)
    fmap _ LolNope = LolNope 

data Suma a b = First' a | Second' b 
    deriving (Eq, Show)

instance Functor (Suma a) where 
    fmap _ (First' a1) =  First' a1
    fmap f (Second' b1) = Second' $ f b1
{-
newType Mu f = InF { outF :: f (Mu f) }
f :: * -> *
Mu :: (* -> *) -> *
InF :: * -> *
-}

data Quant a b = Finance | Desk a | Floor b 

instance Functor (Quant a) where
    fmap _ Finance = Finance 
    fmap _  (Desk a1) = Desk a1
    fmap f (Floor b ) = Floor (f b)

data K a b = K a  -- either is th constant functo or with flip

instance Functor (K a) where 
    fmap _ (K a1 ) = K a1



newtype Flip
  (f :: Type -> Type -> Type) 
  (a :: Type)  
  (b :: Type) = Flip (f b a)

newtype K1 a b = K1 a

instance Functor (Flip K1 a) where 
    fmap :: (a2 -> b) -> Flip K1 a1 a2 -> Flip K1 a1 b
    fmap f (Flip (K1 a2)) = Flip $ K1 (f a2)

data EvilGoateeConst a b = GoatyConst b 

instance Functor (EvilGoateeConst a) where
    fmap f (GoatyConst b) = GoatyConst $ f b

data LiftItOut f a = LiftItOut (f a)

instance Functor f => Functor (LiftItOut f) where
    fmap f (LiftItOut fa ) = LiftItOut (fmap f fa)

--6 
data Parappa f g a = DaWrap (f a) (g a)

instance (Functor f, Functor g) => Functor (Parappa f g) where
    fmap :: (Functor f, Functor g) =>(a -> b) -> Parappa f g a -> Parappa f g b
    fmap f (DaWrap fa ga) = DaWrap (fmap f fa) (fmap f ga)

data IgnoreOne f g a b = IgnoringSomething (f a) (g b)

instance Functor g => Functor (IgnoreOne f g a) where
    fmap f (IgnoringSomething fa ga) = IgnoringSomething fa (fmap f ga)

data Notorious g o a t = Notorious (g o) (g a) (g t)

instance Functor g => Functor (Notorious g o a) where
    fmap f (Notorious go ga gt) =Notorious go ga (fmap f gt)

data List a = Nil | Const a (List a)

instance Functor List where 
    fmap :: (a -> b) -> List a -> List b
    fmap _ Nil = Nil
    fmap f (Const a1 list) = Const (f a1) (fmap f list)

data GoatLord a = NoGoat | OneGoat a 
                 | MoreGoats (GoatLord a) (GoatLord a) (GoatLord a)

instance Functor GoatLord where 
    fmap _ NoGoat = NoGoat
    fmap f (OneGoat a1) = OneGoat (f a1)
    fmap f (MoreGoats g1 g2 g3) = MoreGoats (fmap f g1) (fmap f g2) (fmap f g3)


data TalkToMe a = Halt | Print String a | Read (String -> a)

instance Functor TalkToMe where
    fmap _ Halt = Halt
    fmap f (Print s a1) = Print s (f a1)
    fmap f (Read g) = Read (fmap f g)

--applicatives
added :: Maybe Integer
added = (+3) <$> (lookup 3 $ zip [1, 2, 3] [4, 5, 6])

y :: Maybe Integer
y = lookup 3 $ zip [1, 2, 3] [4, 5, 6]

z :: Maybe Integer
z = lookup 2 $ zip [1, 2, 3] [4, 7, 6]

tupled :: Maybe (Integer, Integer)
tupled = (,) <$> y <*> z

x :: Maybe Int
x = elemIndex 3 [1, 2, 3, 4, 5]

ygrek :: Maybe Int
ygrek = elemIndex 4 [1, 2, 3, 4, 5]

max' :: Int -> Int -> Int
max' = max

maxed :: Maybe Int
maxed = max' <$> x <*> ygrek

xs = [1, 2, 3]
ys = [4, 5, 6]

ics :: Maybe Integer
ics = lookup 3 $ zip xs ys

igrec :: Maybe Integer
igrec = lookup 2 $ zip xs ys

summed :: Maybe Integer
summed =  fmap sum $ (,) <$> ics <*> igrec