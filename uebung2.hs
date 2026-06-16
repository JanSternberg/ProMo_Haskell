-- Aufgabe 1

d = maximum "Toni Kroos"

-- Aufgabe 2 Funktionen

allegleich :: Integer -> Integer -> Integer -> Bool
allegleich x y z = x == y && y == z

ungerade :: Integer -> Bool
ungerade x = x `mod` 2/= 0

-- Aufgabe 3 Funktionen mit Listen

ende :: String -> Char
ende xs = xs !! (length xs -1)

rest :: String -> String
rest (_:xs) = xs

rest' :: String -> String
rest' xs = drop 1 xs

-- Aufgabe 4 List-Comprehension

vokale :: String -> String
vokale xs = [ x | x <- xs, x `elem` "AEIOUaeiou"]

leange :: String -> Integer
leange xs = sum [1 | _ <- xs]

--d 
div8Rest4 :: Int -> Int -> [Int]
div8Rest4 n m = [x | x <- [n..m], x `mod` 8 == 4]

--e
geradeZahlen2 :: [Int] -> [Int]
geradeZahlen2 xs = [if x `mod` 2 == 0 then x else 2*x | x <- xs]

--f
pytri :: Int -> [(Int, Int, Int)]
pytri n = [(a,b,c) | a <- [1..n], b <- [1..a], c <- [1..b], a^2 == b^2 + c^2]

--g


