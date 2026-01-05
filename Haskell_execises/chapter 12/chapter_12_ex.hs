import Data.Either (partitionEithers)

notThe :: String -> Maybe String
notThe t 
    |  t == "the" = Nothing
    | otherwise = Just t

replaceThe :: String -> String
replaceThe s = unwords (go (words s))
  where
    go :: [String] -> [String]
    go [] = []
    go (h : t) = case notThe h of
        Nothing -> "a" : go t
        Just w -> w : go t


-- replaceThe :: String -> String 
-- replaceThe [] = []
-- replaceThe t = 
--     let currentWord = takeWhile (/=' ') t 
--         rest = dropWhile (/=' ') t in
--         case notThe currentWord of
--             Just currentWord -> currentWord ++ " " ++ replaceThe rest
--             Nothing -> "a " ++ replaceThe rest 

countTheBeforeVowel :: String -> Int
countTheBeforeVowel t = length (go (words t))
    where 
        go :: [String] -> [String]
        go [] = []
        go (x : xs) = case notThe x of
            Just x -> go xs
            Nothing -> if (head $ head xs) `elem` "aeiou" 
                then "a" : go xs 
                else go xs


newtype Word' = Word' String
    deriving (Eq, Show)
vowels = "aeiou"

mkWord :: String -> Maybe Word'
mkWord t = if vocale t > consoane t then Nothing else Just (Word' t)
    where 
        vocale :: String -> Int 
        vocale s = length ( filter(`elem` vowels) s)

        consoane :: String -> Int 
        consoane w = length ( filter(`notElem` vowels) w)

data Nat = Zero | Succ Nat
    deriving (Eq, Show)

natToInteger :: Nat -> Integer
natToInteger Zero = 0
natToInteger (Succ a) = 1 + natToInteger a 


integerToNat :: Integer -> Maybe Nat
integerToNat x 
    | x < 0     = Nothing 
    | x == 0    = Just Zero
    | otherwise = Just (Succ (go (x - 1)))
    where 
        go :: Integer -> Nat
        go 0 = Zero
        go i = Succ (go $ i -1)


isJust :: Maybe a -> Bool 
isJust (Just a) = True
isJust Nothing =  False 

isNothing :: Maybe a -> Bool
isNothing Nothing = True
isNothing (Just a) = False 

mayybee :: b -> (a -> b) -> Maybe a -> b
mayybee b f Nothing = b
mayybee b f (Just a) = f a 

catMaybes :: [Maybe a] -> [a]
catMaybes [] = []
catMaybes (head : tail) = case head of
    Nothing -> catMaybes tail
    Just head -> head : catMaybes tail 

flipMaybe :: [Maybe a] -> Maybe [a]
flipMaybe [] = Just [] 
flipMaybe t = if length (go t) == length t then Just (go t) else Nothing
    where 
        go :: [Maybe a] -> [a]
        go [] = []
        go (x : xs ) = case x of 
                Just x -> x : go xs 
                Nothing -> []


lefts' :: [Either a b] -> [a]
lefts'  = foldr go [] --flodr function accumulator list (is implicit) 
    where 
        go :: Either a b -> [a] -> [a]
        go head acc = case head of
            Left head -> head : acc
            Right _   -> acc 

-- foldr :: (Either a b -> ([a],[b]) -> ([a],[b])) 
--          -> ([a],[b]) -> [Either a b] -> ([a],[b])
partitionEithers' :: [Either a b] -> ([a], [b])
partitionEithers' = foldr go ([], [])
    where 
        go :: Either a b -> ([a],[b]) -> ([a],[b])
        go head (accL, accR) = case head of 
            Left head -> (head : accL, accR)
            Right head -> (accL, head : accR)

eitherMaybe' :: (b -> c) -> Either a b -> Maybe c
eitherMaybe' f x = case x of 
    Left x -> Nothing 
    Right x -> Just (f x) 

either' :: (a -> c) -> (b -> c) -> Either a b -> c
either' f g x = case x of 
    Left x  -> f x 
    Right x -> g x 

eitherMaybe'2 :: (b -> c) -> Either a b ->  Maybe c 
eitherMaybe'2 f = either' (const Nothing) (Just . f)  
    
-- Nothing :: Maybe c
-- const :: a -> b -> a
-- Just :: c -> Maybe c
-- f :: b -> c
-- (.) :: (b -> c) -> (a -> b) -> (a -> c)
-- _what :: b -> Maybe c

    -- if either' (\x -> Nothing) f x == Nothing 
    -- then Nothing
    -- else Just (either' (\x -> Nothing) f x) 


--iterate :: (a -> a) -> a -> [a]         
--unfoldr :: (b -> Maybe (a, b)) -> b -> [a]

myIterate :: (a -> a) -> a  -> [a]
myIterate f x = x : myIterate f (f x) 

myUnfoldr :: (b -> Maybe (a, b)) -> b -> [a]
myUnfoldr f x = case f x of 
    Just (a, b) -> a : myUnfoldr f b 
    Nothing -> []


betterIterate :: (a -> a) -> a -> [a]
betterIterate f x = myUnfoldr (\a -> Just (a, f a)) x

data BinaryTree a = Leaf | Node (BinaryTree a) a (BinaryTree a)
    deriving (Eq, Ord, Show)


unfold :: (a -> Maybe (a, b, a)) -> a -> BinaryTree b 
unfold f x = case  f x of
    Just (a1, b, a2) -> Node (unfold f a1) b (unfold f a2)
    Nothing -> Leaf 

treeBuild :: Integer -> BinaryTree Integer 
treeBuild n = unfold g 0 
    where 
        g :: Integer -> Maybe (Integer, Integer, Integer)
        g x
            | x >= n = Nothing
            | otherwise = Just (x + 1, x, x +1 )