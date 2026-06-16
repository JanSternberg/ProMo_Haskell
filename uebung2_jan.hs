-- Aufgabe 1 Ausdrücke und Typen

a :: Int
a = 463266 `mod` 1542

b :: Char
b = succ 'G'

c :: Bool
c = even 3

d :: Char
d = maximum "Toni Kroos"

e :: Bool
e = elem 3 [1..5]

f :: Int
f = sum [1..5]

g :: [String]
g = words "You were expecting a string but it was me, Dio!"

h :: String
h = fst ("mambo", 5)

-- Aufgabe 2 Funktionen

alleGleich :: Integer -> Integer -> Integer -> Bool
alleGleich x y z = x == y && y == z 

ungerade :: Integer -> Bool
ungerade x = mod x 2 /= 0 


-- Aufgabe 3

ende :: String -> Char
ende xs = xs !! (length xs -1) 

rest :: String -> String
rest xs@(_:x) = x


-- Aufgabe 4
--a
laenge :: String -> Int
laenge xs = sum [1 | _ <- xs]

--b
vokale :: String -> String
vokale xs = [ x | x <- xs, x `elem` "AEIOUaeiou"]

--c
faktoren :: Int -> [Int]
faktoren zahl = [ x | x <- [1..zahl], zahl `mod` x == 0]

-- d
div8Rest4 :: Int -> Int -> [Int]
div8Rest4 y z  = [ x | x <- [y..z], x `mod` 8 == 4]

-- e
