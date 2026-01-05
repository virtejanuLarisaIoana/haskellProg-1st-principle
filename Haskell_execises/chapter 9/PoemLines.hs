module PoemLines where 
import Data.Char

firstSen = "Tyger Tyger, burning bright\n"
secondSen = "In the forests of the night\n"
thirdSen = "What immortal hand or eye\n"
fourthSen = "Could frame thy fearful\
\ symmetry?"
sentences = firstSen ++ secondSen ++ thirdSen ++ fourthSen

myLines :: String -> [String]
myLines [] = []
myLines x = 
    let 
        line = takeWhile (/='\n') x 
        rest = drop 1 (dropWhile (/='\n') x ) 
    in line : myLines rest 

shouldEqual =
    [ "Tyger Tyger, burning bright"
    , "In the forests of the night"
    , "What immortal hand or eye"
    , "Could frame thy fearful symmetry?"
    ]

main :: IO ()
main =
    print $
    "Are they equal? "
    ++ show (myLines sentences == shouldEqual)


--REPL built functions: 
{-
1. Given the above, how might we write a filter function that would
give us all the multiples of 3 out of a list from 1–30?
filter (\x -> ( rem x 3 ) == 0) [1..30]

2. Recalling what we learned about function composition, how
could we compose the above function with the length function
to tell us how many multiples of 3 there are between 1 and 30?
length . filter  (\x -> ( rem x 3 ) == 0) $ [1..30]


-}
myWords :: [Char] -> [[Char]]
myWords [] = []
myWords x = 
            let t = dropWhile (==' ') x
            in if t == [] then []
                else 
                    let word = takeWhile (/=' ') t
                        rest = dropWhile (/=' ') t
                    in word : myWords rest 

myFilter :: String -> [String]
myFilter [] = []
myFilter xs = filter (\x ->  notElem x ["the", "a", "an" ]) $ myWords xs 

--zipping
myZip :: [a] -> [b] -> [(a, b)]
myZip _ [] = []
myZip [] _ = []
myZip (a : as) (b : bs) = (a, b) : (myZip (as) (bs))  

zipWitha :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWitha _ _ [] = []
zipWitha _ [] _ = []
zipWitha f a b = f (head a) (head b) : zipWitha f (tail a) (tail b)

--takes just the upper case letters:
justUpper :: [Char] -> [Char]
justUpper xs = filter isUpper xs 

--capitalizes a word: 
cap :: [Char] -> [Char]
cap (x : xs) = (toUpper x ): xs 

capWoot :: [Char] -> [Char]
capWoot "woot" = "WOOT"
capWoot t = cap t 

--first letter capitalized:

jstFirst :: [Char] -> Char
jstFirst t = toUpper .  head $ t