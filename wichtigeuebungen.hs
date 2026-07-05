--Aufgabe 3
{-
double :: Integer -> Integer
double a = a * 2 

--b
vierfach :: Integer -> Integer
vierfach a = a * 4 

-- Aufgabe 4
--a
[Int] -> Int -> Bool
--b
head [] :: a
[]:[]

--c
tail [Int] :: Num a => a

--d
String  -> String -> Bool

--e
f -> Int -> String -> String
"ice"

--f 
f -> Int -> String -> String
"ock"

--g
f -> [Int] -> Int
5

--h
f -> [Int] -> Int
5


--uebungsblatt 2: List Comprehension
Int -> f -> Int -> Int

--b
'H'
It :: Char

--c
False
Bool

--d
's'
It :: Char

--e
True
It : Bool

--f
15 
it: Int

--g
["You", "were", "expecting"]
It :: [String]

--h
"mambo"
it :: String
-}

--Aufgabe2
--a
alleGleich :: Integer -> Integer -> Integer -> Bool
alleGleich a b c 
                | a == b && b == c   = True
                | otherwise     = False

--b
ungerade :: Integer -> Bool
ungerade a = a `mod` 2 == 1 
-- ungerade a = even ( a + 1)

--Aufgabe 3
--a
ende :: String -> Char
ende [x]    = x
ende (x:xs) = ende xs

--b
rest :: String -> String
rest (x:xs) = xs

--Aufgabe 4
--a
{-
length' :: String -> Int
length' []     = 0
length' (x:xs) = 1 + length' xs

--a2
lenght'' :: String -> Int
lenght'' ls = sum [ 1 | a <- ls]

--b
vokale :: String -> String
vokale []       = []
vokale (x:xs)   | x `elem` ['a','e','i','o','u'] = x : vokale xs
                | otherwise = vokale xs

vokale' :: String -> String
vokale' ls = [x | x <- ls, x `elem` ['a','e','i','o','u']]

vokale'' :: String -> String
vokale'' ls = [x | x <- ls, x `elem` "aeiouAEIOU"]
--c
faktoren :: Int -> [Int]
faktoren n = [ a | a <- [1..n], n `mod` a == 0]

--e
geradeZahlen :: [Int] -> [Int]
geradeZahlen ls = [if n `mod` 2 == 0 then n else n*2 | n <- ls]
-}

--Blatt 3
--Aufgabe4
--a
lenght' :: String -> Int
lenght' [] = 0
lenght' (x:xs) = 1 + lenght' xs

lenght'' :: [a] -> Int
lenght'' ls = lenght''' ls 0
    where
        lenght''' :: [a] -> Int -> Int
        lenght''' [] acc     = acc
        lenght''' (x:xs) acc = lenght''' xs (acc + 1)

--b

reverse' :: [a] -> [a]
reverse' [] = []
reverse' (x:xs) = reverse' xs  ++ [x] 


reverse'' :: [a] -> [a]
reverse'' []     = []
reverse'' ls = reversing ls []
    where 
        reversing :: [a] -> [a] -> [a]
        reversing [] acc = acc
        reversing (x:xs) acc = reversing xs  (x : acc)

--c
{- 
maximum' :: Ord a => [a] -> a
maximum' []       = error "Empty List"
maximum' [a]      = a
maximum' (x:y:xs) = if x > y then maximum' (x:xs) else maximum' (y:xs)

maximum'' :: (Eq a, Ord a) => [a] -> a
maximum'' [] = error "Empty List"
maximum'' ls = maxi ls []
    where 
        maxi :: [a] -> [a] -> a
        maxi [] (x:xs) = x
        maxi (x:y:xs) acc = maxi xs (if x>y then (x:acc) else (y:acc))

-}

--d 

take' :: Int -> [a] -> [a]
take' 0 a       = []
take' n []      = []
take' n (x:xs)  = x : take' (n-1) xs

take'' :: Int -> [a] -> [a]
take'' n []      = []
take'' 0 [a]     = [a]
take'' n ls  = taking n ls []
    where 
        taking :: Int -> [a] -> [a] -> [a]
        taking 0 _      acc = acc
        taking n (x:xs) acc = taking (n-1) xs (acc ++ [x])


-- Blatt 4 -- Aufgabe 4 
--C
summation :: Int -> Int
summation 0 = 0
summation n = n + summation (n - 1)

{-
Teilmenge, da wir einen Int x Int finite abbilden, beschäftigen wir uns mit einer
endlichen Liste

Abgeschlossenheit:
Die Funktion summation ist abgeschlossen, da für jeden Wert >= 0 ein Fall definiert ist.
Wenn Int = 0 dann ist durch summation 0 = 0 eine Termination gegeben.
bei n>0 haben wir eine reduktion der Zahl n durch n-1 und aufsummieren dieser Menge. Da summation n sich 
wieder selbst aufruft, wird bei einem endlich großen n irgendwann n= 0 erlangt, was dann mit 0 beendet wird und
sich nichtmehr rekursiv aufruft

Definiertheit:
für jeden gefragten Fall von Zahl >= 0 sind alle Fälle definiert, wenn wir von einer
 natürlichen Zahl ausgehen wobei n eine Teilmenge aus N ist und somit eine endliche 
 Zahl.
Das Pattern Matching ist vollst¨andig (summation 0 und summation n). 
Die einzigen verwendeten Operationen sind (+) und (-) auf Int, also definiert.

Abstiegsfunktion:
n ist am ende > da n-1 und sich somit die Menge der Int verringertwodurch wir eine Abstiegsfunktion gegeben haben

Abstiegsfunktion: W¨ahle m(x) = x auf A0
. Im rekursiven Fall n > 0 wird nur summation
(n - 1) aufgerufen, und es gilt
                                    n = m(n) > m(n − 1) = n − 1
Die Abstiegsfunktion nimmt also bei jedem rekursiven Aufruf strikt ab.
Damit terminiert summation fur alle Eingaben ¨ n ≥ 0. Fur negative Eingaben terminiert die ¨
Funktion nicht.


-}

maximal :: [Int] -> Int
maximal (x:xs) = max' x xs
                    where 
                        max' :: Int -> [Int] -> Int
                        max' cmax [] = cmax
                        max' cmax (x:xs) | x > cmax = max' x xs
                                        | otherwise = max' cmax xs
    {-
Gegeben sei folgende Funktion, die den Maximalwert in einer Liste findet. Beweisen Sie, dass die
Hilfsfunktion max' fur jede mögliche endliche Liste vom Typ [Int] terminiert.

Teilmenge: eine endliche Liste N' ist ein Element der Liste N wodurch sie per definition von N 
zu einer endlichen Liste wird. Da N' eine endliche Liste ist, ist sie begrenzt 

Abgeschlossenheit:
Die Hilfsfunktion max' ist abgeschlossen. Dies ergibt sich aus der ersten 
definition, inder für eine leere Liste

Definiertheit:

Abstiegsfunktion

-}


-- Uebungsblatt 5
-- Aufgabe 2
--a 
f :: Int -> Int
f 0 = 1

--b 
f' :: [Int] -> [Int]
f' x = [y | y <- x, y `mod` 2 == 0]

--c

f'' :: (Enum a, Ord a) => a -> a -> () -> ()
f'' x y z = if succ x < y then z else ()

--d
f''' :: (Read a1, Show a2) => String -> a2 -> (a1, String)
f''' x y = (read x, show y)

type Jan = Int
besterTyp :: Jan
besterTyp = 1

{-
f'''' :: Jan -> Jan
type Jan = Int
besterTyp :: Jan
besterTyp = 1

f'''' :: Jan -> Jan
    f'''' add a = besterTyp + 1

-}

data Fuß        = LeftF | RightF deriving Show

data Position   = Goalkeeper | Defender | Midfielder | Forward deriving Show


data Player = P {
                    name        :: String,
                    mannschaft  :: String,
                    nummer      :: Int,
                    dFuß        :: Fuß,
                    position    :: Position
} deriving Show

jan     = P "Jan" "Bayern" 19 LeftF Defender
marc    = P "Marc" "Arsenal" 00 LeftF Goalkeeper 

-- Aufgabe 4
--a
sameTeam :: [Player] -> Bool
sameTeam [] = False
sameTeam (x:y:xs) = (mannschaft x == mannschaft y) && sameTeam (x:xs)

--b

uniqueNumbers :: (Eq Player) => [Player] -> Bool
uniqueNumbers []        = True
uniqueNumbers (p:ps)    = unique (nummer p) ps && uniqueNumbers ps
    where
        unique :: Int -> [Player] -> Bool
        unique n []     = True
        unique n (p:ps) = n /= nummer p && unique n ps

--oder

