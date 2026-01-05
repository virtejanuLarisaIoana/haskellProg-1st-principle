cuv1 :: String 
cuv1 = "x"
cuv2 :: String
cuv2 = "b"

main :: IO ()
main = do
    putStrLn tot
    where tot = (++) cuv1 cuv2



thirdLetter :: String -> Char
thirdLetter x = (!!) x 2


letterIndex :: Int -> Char
letterIndex x = (!!) "Curry is awesome!" (x-1)

rvrs :: String
rvrs = (++) (drop 9 sentence) ((++)(drop 5(take 9 sentence)) (take 5 sentence))
        where sentence = "Curry is awesome"


