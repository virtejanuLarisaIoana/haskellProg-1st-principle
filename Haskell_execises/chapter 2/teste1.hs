sayHello :: String -> IO ()
sayHello x = putStrLn ("Hello, " ++ x ++ "!")

double x = (x * 2) + 11 * x

exerciseTwo x = pi * (x * x)

perimeter x y = x * (2 + y) * 2


add :: Int -> Int -> Int
add = (+) 

-- add 3 4 = 7
-- 3 `add` 4
