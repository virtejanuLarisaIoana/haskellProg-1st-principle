newtype Combine a b =  Combine {unCombine :: (a -> b)}

instance (Semigroup b) => Semigroup (Combine a b) where
    Combine f <> Combine g =  Combine $ \a -> (f a) <> (g a)
        -- f a 

newtype Comp a = Comp { unComp :: ( a -> a)}

instance (Semigroup a) => Semigroup (Comp a) where
    Comp f <> Comp g = Comp $ f . g 

data Validation a b = Failure a | Success b 
    deriving (Eq, Show)

instance Semigroup a => Semigroup (Validation a b) where
    Success b <> _ = Success b 
    Failure a <> Failiure d = Failure $ a <> d
    Failure a <> Success b = Success b 

data Trivial = Trivial 
    deriving (Eq, Show)

instance Semigroup Trivial where
    Trivial <> Trivial = Trivial

instance Monoid Trivial where 
    mempty = Trivial
    mappend = (<>)


newtype Identity a = Identity a 
    deriving Show

instance Semigroup a => Semigroup (Identity a) where 
    (Identity a) <> (Identity a') = Identity $ a <> a'

instance Monoid (Identity a) where
    mempty = Identity a
    mappend = (<>)

