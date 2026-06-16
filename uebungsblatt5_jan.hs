-- Übungsblatt 5
-- Aufgabe 1

{-

(a) [9, 12, 18]                 ::  Num a => [a]
(b) "che" ++ ['e', 's', 'e']    ::  [Char]
(c) [1 + 1, 2.0 * 1, 3 - 1]     ::  Fractional a => [a]
(d) [("a" : "bba", 1972), ("slip" ++ "knot", 1995)] :: FALSCH
(e) (2000, "Bernd") == (1.1, [])::  Falsch (Vergleich) :: ([Int], [Char]) -> Bool
(f) [1930, 1950, [1978, 1986, [2022]]]  ::  Num a => [a]  -> Typerror da Fehler (Liste in Liste aus Zahlen --> Typeerror)
(g) [[[1], [2] ++ [3]], [], [[5], [6]]] ::  [[[a]]]
(h) () /= (10, 'M')                     ::  False

-}

-- Aufgabe 2
{-

(a) f 0 = 1
    f n = n * f (n - 1) 
    :: (Eq a, Num a) => a -> a

(b) f x = [y | y <- x, y `mod` 2 == 0]
    :: Integral a => [a] -> [a]

(c) f x y z = if succ x < y then z else ()
    :: (Ord a, Enum a) => a -> a -> () -> ()

(d) f x y = (read x, show y)
    :: (Read a, Show b) => String -> b -> (a, String)

-}

-- Aufgabe 3

data Player     = Player Name Mannschaft Number Foot Position

type Name       = String
type Mannschaft = String
type Number     = Int
data Foot       = LeftF | RightF deriving (Show, Eq)
data Position   = Goalkeeper | Defender | Midfielder | Forward deriving (Show, Eq)

jan = Player "Jan" "Arsenal" 2 RightF Goalkeeper



-- Aufgabe 4

lukas   = Player  "Lukas" "Bayern"    3   RightF  Defender
maria   = Player  "Maria" "München"   12  LeftF   Forward
patri   = Player  "Patri" "London"    9   LeftF   Midfielder
johan   = Player  "Johan" "Günzach"   9   RightF  Forward

team = [jan, lukas, maria, patri, johan]

getMannschaft :: Player -> Mannschaft
getMannschaft (Player _ mannschaft _ _ _)   = mannschaft

getNumber :: Player -> Number
getNumber (Player _ _ number _ _ )          = number
--a

sameTeam :: [Player] -> Bool 
sameTeam []     = True
sameTeam [_]    = True
sameTeam (x:y:xs)   | getMannschaft x == getMannschaft y = sameTeam (y:xs)
                    | otherwise                          = False

--b
uniqueNumbers :: [Player] -> Bool
uniqueNumbers []    = True
uniqueNumbers [x]   = True
uniqueNumbers  (x:xs) = and [getNumber x /= getNumber z | z <- xs ]


--c
positiions = [Goalkeeper, Defender, Forward, Midfielder]

getPosition :: Player -> Position
getPosition (Player _ _ _ _ position) = position

coverPositions :: [Player] -> Bool
coverPosition (x:xs) = 

