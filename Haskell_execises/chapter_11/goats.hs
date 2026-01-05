{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE FlexibleInstances #-}

import Data.Char 
import Distribution.Compat.Lens (_1)
import Data.Text.Array (new)
import Text.Read (Lexeme(String))
import Data.ByteString (group)
import Text.Printf (IsChar(toChar))


class TooMany a where
    tooMany :: a -> Bool

instance TooMany Int where
    tooMany :: Int -> Bool
    tooMany n = n > 42

instance TooMany (Int, String) where
    tooMany (n, s) = n > 42 

instance TooMany (Int, Int) where
    tooMany (n, m) = (n+m)>42

instance  (Num a, TooMany a) => TooMany (a,a) where
    tooMany (a1, a2) = tooMany (a1 + a2)


newtype Goats =
    Goats Int deriving (Eq, Show, TooMany)


data Person =
    Person { name :: String
            , age :: Int }
    deriving (Eq, Show)


data GuessWhat =
    ChickenButt deriving (Eq, Show)

data Id a =
    MkId a deriving (Eq, Show)

data Product a b =
    Product a b deriving (Eq, Show)

data Sum a b = First a | Second b
    deriving (Eq, Show)

data RecordProduct a b =
    RecordProduct { pfirst :: a, psecond :: b }
    deriving (Eq, Show)

newtype NumCow = NumCow Int
    deriving (Eq, Show)

newtype NumPig = NumPig Int
    deriving (Eq, Show)

data Farmhouse = Farmhouse NumCow NumPig
    deriving (Eq, Show)

type Farmhouse' = Product NumCow NumPig


data OperatingSystem =
    GnuPlusLinux
    | OpenBSDPlusNevermindJustBSDStill
    | Mac
    | Windows
    deriving (Eq, Show)

data ProgLang =
    Haskell
    | Agda
    | Idris
    | PureScript
    deriving (Eq, Show)

data Programmer =
    Programmer {  os :: OperatingSystem, 
                lang :: ProgLang }
    deriving (Eq, Show)


allOperatingSystems :: [OperatingSystem]
allOperatingSystems = [ GnuPlusLinux
                , OpenBSDPlusNevermindJustBSDStill
                , Mac
                , Windows ]

allLanguages :: [ProgLang]
allLanguages = [Haskell, Agda, Idris, PureScript]

allProgrammers :: [Programmer]
allProgrammers = [ Programmer os lang | os <- allOperatingSystems, lang <- allLanguages ]
--allProgrammers =  OperatingSystem ProgLang 

data BinaryTree a = Leaf | Node (BinaryTree a) a (BinaryTree a)
    deriving (Eq, Ord, Show)

insert' :: Ord a => a -> BinaryTree a -> BinaryTree a
insert' b Leaf = Node Leaf b Leaf
insert' b (Node left a right) 
    | b == a = Node left a right
    | b < a  = Node (insert' b left) a right
    | b > a  = Node left a (insert' b right)

mapTree :: (a -> b) -> BinaryTree a -> BinaryTree b
mapTree _ Leaf = Leaf
--map f (Node left a right) =  Node left (f a) right 
mapTree f (Node left a right) =  Node  (mapTree f left) (f a) (mapTree f right)

testTree' :: BinaryTree Integer
testTree' = Node (Node Leaf 3 Leaf) 1 (Node Leaf 4 Leaf)

mapExpected :: BinaryTree Integer
mapExpected = Node (Node Leaf 4 Leaf) 2 (Node Leaf 5 Leaf)

mapOkay = if mapTree (+1) testTree' == mapExpected 
    then print "yup OK!"
    else error "test failed!"


preorder :: BinaryTree a -> [a]
preorder Leaf = []
preorder (Node left a right) = ( a : preorder left)  ++ (preorder right) 

inorder :: BinaryTree a -> [a]
inorder Leaf = []
inorder (Node left a right) = (inorder left) ++ [a] ++ (inorder right)

postorder :: BinaryTree a -> [a]
postorder Leaf = []
postorder (Node left a right) = (postorder left ) ++ (postorder right) ++ [a]


testTree :: BinaryTree Integer 
testTree = Node ( Node Leaf 1 Leaf) 2 (Node Leaf 3 Leaf)

testPreorder :: IO ()
testPreorder = if preorder testTree == [2, 1, 3]
    then putStrLn "Preorder fine!"
    else putStrLn "Bad news bears."

testInorder :: IO ()
testInorder = if inorder testTree == [1, 2, 3]
    then putStrLn "Inorder fine!"
    else putStrLn "Bad news bears."

testPostorder :: IO ()
testPostorder = if postorder testTree == [1, 3, 2]
    then putStrLn "Postorder fine!"
    else putStrLn "Bad news bears"

main :: IO ()
main = do
    testPreorder
    testInorder
    testPostorder

{-foldTree :: (a -> b -> b) -> b -> BinaryTree a -> b
foldTree _ _ Leaf = Leaf
foldTree f b (Node left a right) = 
    -}

caesarCipher :: [Char] -> Int -> [Char]
caesarCipher [] _ = []
caesarCipher (x : xs) n = if isUpper x then
    chr (( ord x + n) `mod` 65 `mod` 26 + 65) : caesarCipher xs n 
    else 
        chr (( ord x + n) `mod` 97 `mod` 26 + 97) : caesarCipher xs n 


{-
vignereCipher :: [Char] -> [Char] -> [Char]
vignereCipher clearText key = go clearText "" key key
  where 
    go :: String -> String -> String -> String -> String
    -- go remainingClearText cipherText fullKey remainingKey = 
    go (' ' : xs) ct key ks = go xs (' ' : ct) key ks -- ' ' : vignereCipher xs ks
    go (x : xs) ct key (k : ks) = go xs newCT key ks
      where
        newCT = chr (( ord x + ord k) `mod` 65 `mod` 26 + 65) : ct
    go xs ct key [] = go xs ct key key
    go [] ct _ _ = reverse ct  
-}

newtype ClearText = ClearText String
newtype Key = Key String
newtype RemainingKey = RemainingKey String

{-}
vignereCipher :: String -> String -> String
vignereCipher clearText keyString = go keyString clearText keyString
  where 
    go :: String -> String -> String -> String
    -- go  fullKey remainingClearText remainingKey = 
    go key (' ' : xs)  ks = ' ' : remCT
        where 
            remCT :: String
            remCT = go ks key xs -- ' ' : vignereCipher xs ks
    go key (x : xs)  (k : ks) = cipherChar : remCT
      where
        cipherChar = chr (( ord x + ord k) `mod` 65 `mod` 26 + 65) 
        remCT = go key xs  ks
    go key xs  [] = go key xs key
    go _key [] _ks = ""  
-}
    -- can also do with the respective datatype

isSubseqOf :: (Eq a) => [a] -> [a] -> Bool
isSubseqOf [] _ = True
isSubseqOf _ [] = False
isSubseqOf xs@(x : xt) (t : ts) 
    | x == t = True && (isSubseqOf xt ts)
    | otherwise = isSubseqOf xs ts


myWords :: [Char] -> [[Char]]
myWords [] = []
myWords x = --t : (takeWhile (/=' ') x) : myWords (takeWhile (/=' ') x)
            let t = dropWhile (==' ') x
            in if t==[] then []
                  else 
                    let word = takeWhile (/=' ') t
                        rest = dropWhile (/=' ') t
                    in word : myWords rest

capitalizeWords :: String -> [(String, String)]
--capitalizeWords _ = []
capitalizeWords t = 
    map capitalizeWords (words t)
    where 
        capitalizeWords w@(x:xs) = (w, toUpper x : xs)
        capitalizeWords [] =([], [])

capitalizeWord :: String  ->  String
capitalizeWord (x:xs) = toUpper x : xs 

{-
capitalizeParagraph :: [Char] -> [Char] 
capitalizeParagraph sen = concat upperParagraphs
    where 
        -- "hey there. ce faci." ==> ["hey there.", " ce faci."]
        paragraphs :: [String]
        paragraphs = go sen
            where 
                go :: String -> [String]
                go "" = []
                go ps = firstParagraph : remParagraphs
                    where 
                        firstParagraph = concat [(takeWhile (\c -> c /= '.')) ps, "."]
                        remParagraphs = go (tail $ dropWhile (\c -> c /= '.') ps)   

        -- ["hey there.", " ce faci."] ==> ["Hey there.", " Ce faci."]
        upperParagraphs :: [String]
        upperParagraphs = go paragraphs
            where 
                go :: 
                    [String] -- old paragraphs (uncapitalized) 
                    -> [String] -- Final paragraphs (capitalized)
                go [] = []
                go (p : ps) = toUpperParagraph p : go ps
            
        toUpperParagraph :: String -> String
        toUpperParagraph "" = ""
        toUpperParagraph (' ' : ps) = ' ' : toUpperParagraph ps
        toUpperParagraph (p : ps) = toUpper p : ps
-}

capitalizeParagraph :: [Char] -> [Char] 
capitalizeParagraph "" = [] 
capitalizeParagraph ps = firstParagraph ++ remParagraphs
    where 
        firstParagraph :: String 
        firstParagraph = toUpperParagraph $ takeWhile (/= '.') ps ++ "."

        remParagraphs :: String
        remParagraphs = capitalizeParagraph (tail $ dropWhile (/= '.') ps)   

        toUpperParagraph :: String -> String
        toUpperParagraph "" = ""
        toUpperParagraph (' ' : ps) = ' ' : toUpperParagraph ps
        toUpperParagraph (p : ps) = toUpper p : ps

phoneKey :: DaPhone
phoneKey = DaPhone [('1', "1"), ('2' , "abc2"), ('3', "def3"), ('4', "ghi4"), ('5' , "jkl5") , 
            ('6', "mno6"), ('7', "pqrs7"), ('8' , "tuv8"), ('9',"wxyz9"), ('0', " 0" )]

data DaPhone = DaPhone [(Char, String)]



reverseTaps :: DaPhone -> Char -> [(Char, Int)]

reverseTaps (DaPhone phoneLayout) c = if isUpper c then ('*', 1) : ex else ex 
        where 
            ex = case findKey c of
                    Nothing -> []
                    Just (a, b) -> case tapsNumber c b 1 of 
                        Nothing -> []
                        Just n -> [(a, n)]
                        --(a, tapsNumber c b 1)
                    
            --;a-Just ('2' , "abc2"),  u- Just ('8' , "tuv8"), & - Nothing
            findKey :: Char -> Maybe (Char, String)
            findKey c' = case findList of
                    [num] -> Just num
                    _ -> Nothing
                    where 
                        findList = 
                            [ t 
                            | t <-  phoneLayout
                            , (toLower c') `elem` (snd t)
                            ]

            tapsNumber :: Char -> String -> Int-> Maybe Int 
            tapsNumber _ [] _ = Nothing
            tapsNumber c (x : xs) counter =  
                if x == toLower c 
                then Just counter
                else tapsNumber c xs (counter + 1)

convo' :: String -> String
convo' [] = []
convo' (x : xs) = [ fst t | t <- reverseTaps phoneKey x ]++ convo' xs 


convo :: [String] -> [String]
convo [] = []
convo  xs = map convo' xs 

mostPopularLetter :: String-> (Char, Int)
mostPopularLetter (x : xs) = undefined {--max go 
    where 
        go :: Char -> [Int] -> 
        go c' = sum . filter c [snd t | t <- (reverseTaps phoneKey x) : (reverseTaps phoneKey xs)]


    -}

message = "Wanna play 20 questions"

test :: String -> [Int] 
test [] = []
test (c : cs) = (length (filter (==c) $ convo' (cs)) ): test cs


data Expr = Lit Integer | Add Expr Expr


eval :: Expr -> Integer
eval (Lit a) = a 
eval (Add ex1 ex2 )= eval ex1 + eval ex2  

printExpr :: Expr -> String
printExpr (Lit a) = show a 
printExpr (Add ex1 ex2 ) = (printExpr ex1) ++ "+" ++ (printExpr ex2)