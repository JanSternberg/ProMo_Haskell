--variablen
answer = 42
const' :: a -> b -> a
const' x _ = x


satz = (let egg = "ei" in "ein " ++ egg)

--Tuple
tuple1 :: (Char, Char)
tuple1 = ('a', 'b')

--Unit Type
meinUnit :: ()
meinUnit = ()

--Listen
liste :: [a] -> [a]             --typsignatur
liste a = a

-- Funktionen und Listenkonstruktion
--      ich ordne ein element einem anderen zu f(x) = y

funktion1 :: Show a => a -> String
funktion1 a = (let x = show a in "Zahl " ++ x)

add1 :: Num a => a -> a
add1 a = a +1 

-- Funktionstypen (bestehen aus zwei Typen mit einem Pfeil dazwischen)
--      Hat min ein Argument und genau ein Ergebnis (Zahl, Tuple, Liste, String)
funktion2 :: (Num a, Ord a, Eq a) => a -> Bool
funktion2 a | a > 3     = True
            | a == 3    = True
            | otherwise = False


triple3Wert :: (a,a) -> a
triple3Wert (x,_) = x



-- where-Klausel
--- wehre-Klausel stellt besondere Syntax dar, um Top-Level
--- Definitionen umzusatzen. Sie hat die gleiche Funktionalität wie let, 
--- ist aber selbst kein Ausdruck
times5 :: Int -> Int
times5 x = five * x 
            where 
                five = 5



--if_then_else
check :: (Num a, Eq a) => a -> a
check x = if x == 3 then 3 else x


--patternmatch
patternmatch :: (Num a, Eq a) => a -> String
patternmatch 1 = "one"
patternmatch 2 = "zwei"
patternmatch 3 = "drei"
patternmatch 4 = "vier"
patternmatch _ = "Others"


--rekursion
-- wichtig: bei rekursion immer was ist wenn leer, basisfall und durchloopen / rekursiven Fall
last' :: [a] -> a
last' []         = error "empty List"
last' [x]        = x
last' (x:xs)     = last' xs

-- Endrekursion mit acc

sumNum :: (Eq a,Num a) => a -> a
sumNum n = summing n 0 
        where 
            summing :: (Eq a, Num a) => a -> a -> a
            summing 0 acc = acc
            summing n acc = summing (n-1) (acc + 1)

data Tiergehege = Empty | G String Tiergehege deriving Show
zoo = G "Zebra" (G "Loewe"(G "Elephant" Empty))

n_tier :: Tiergehege -> Int -> String 
n_tier (G x _) 0    = x
n_tier (G x rest) n = n_tier (rest) (n-1)
n_tier Empty _      = error "kein"

data Tier = T {
    name    :: String,
    anzahl  :: Int
} deriving Show

tier = T "Elephant" 3

instance Eq Tier where
    (==) :: Tier -> Tier -> Bool
    (T x _)   == (T y _) = x == y
    _         ==    _   = False

    
elephant = T "Elephant" 1
pinguin  = T "Pinguin" 1


