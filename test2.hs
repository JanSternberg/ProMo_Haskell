--Übungsblatt 6

--Aufgabe 1

data Rolle      = Crewmate | Imposter               deriving (Show, Enum, Eq)
data Zustand    = Tot | Lebendig                    deriving (Show, Enum, Eq)
data Farbe = Blau | Rot | Lila | Gelb | Rosa deriving (Show, Enum, Eq)

data Astronaut = A {
    benutzername    :: String,
    rolle           :: Rolle,
    zustand         :: Zustand,
    aufgabe         :: [String],
    farbe          :: Farbe
    }


instance Eq Astronaut 
    where
        (==) :: Astronaut -> Astronaut -> Bool
        (A b r z a f1) == (A b2 r2 z2 a2 f2) = f1 == f2

instance Show Astronaut
    where 
        show :: Astronaut -> String
        show a = benutzername a ++ ":" ++ show (farbe a)


jan     = A "Jan" Crewmate Lebendig ["Töte"] Rot
marc    = A "Marc" Imposter Tot ["Suche"] Rot

istCrewmate :: Astronaut -> Bool
istCrewmate a = rolle a == Crewmate

istImposter ::  Astronaut -> Bool
istImposter a = rolle a == Imposter
istImposter (A _ r _ _ _) = r == Imposter

istLebendig ::  Astronaut -> Bool 
istLebendig (A _ _ z _ _) = z == Lebendig
istLebendig a = zustand a == Lebendig

istTot ::  Astronaut -> Bool
istTot (A _ _ z _ _) = z == Tot
istTot a = zustand a == Tot

--Aufgabe 2

data ML a = E | L a (ML a) deriving Show

list :: ML Integer
list  = L 1 (L 2 ( L 3 (L 4 E)))

myHead :: (ML a) -> a
myHead E = error "Empty List"
myHead (L x _) = x

myAppend :: ML a -> ML a -> ML a
myAppend E (L x a)      = L x a 
myAppend (L x a) E      = L x a
myAppend (L x y) ys     = L x (myAppend y ys)


myAdd :: (Num a) => ML a -> ML a -> ML a
myAdd E xs = xs
myAdd xs E = xs
myAdd (L x y) (L a b) = L (x + a) (myAppend y b)

--e
myString :: (Show a) => ML a -> String
myString E        = ""
myString (L x E)  = show x
myString (L x xs) = show x ++ ", " ++ myString xs


--Aufgabe 3
length' :: [a] -> Int
length' [] = 0
length' (x:xs) = foldr (\_ acc -> 1 + acc) 0 (x:xs)

length'' :: [a] -> Int
length'' []     = 0
length'' ls = foldl (\acc _ -> 1 + acc) 0 ls


any' :: (a -> Bool) -> [a] -> Bool
any' _ [] = False
any' f xs = foldr (\x acc -> acc || f x ) False xs

--c
maximum' :: (Ord a) => [a] -> a
maximum' []         = error "Empty List"
maximum' [a]        = a
maximum' (x:y:xs)  
    | x > y         = maximum' (x:xs)
    | otherwise     = maximum' (y:xs)



maximum1 :: (Ord a) => [a] -> a
maximum1 [] = error "Empty List"
maximum1 (x:xs) = foldr (\y acc -> if y > acc then y else acc) x xs 



--Uebungsaufgabe 7
--Aufgabe 1
--a
elem' :: (Eq a) => a -> [a] -> Bool
elem' _ []      = False
elem' a xs  = foldr (\x acc -> if a == x then True else acc) False xs

--b
all' :: (a -> Bool) ->  [a] -> Bool
all' _ []       = True
all' f ls   = foldr (\x acc -> f x && acc) True ls

--c
reverse' :: [a] -> [a]
reverse' [] = []
reverse' xs = foldr (\x acc -> acc ++ [x]) [] xs
reverse' xs = foldl (\acc x -> x : acc) [] xs


--d
takeWhile' :: (a -> Bool) -> [a] -> [a]
takeWhile' _ [] = []
takeWhile' f xs = foldr (\x acc -> if f x then x:acc else []) [] xs

--Aufgabe 2
foo x = x * 4
foo' = (*4)

bar x = x + 1
foob x  = bar (bar x)
foob'   = bar . bar

fooc x y    = (y,x)
fooc'       = flip (,)

food x  = x `mod` 2 == 1
food'   =  (1 ==) . (`mod` 2)


fooe x  = sqrt (5 * (sum (take x [1..50])))
fooe'   = sqrt . (*5) . sum . flip take [1..50]

foof (x:_)  = "River" ++ [x] ++ "Plate"
foof'        = ("River" ++) . (: "Plate") . head


--8. Monoide 
--1 (b)
data RGB = RGB (Int, Int, Int)

instance Semigroup RGB
    where
        (<>) :: RGB -> RGB -> RGB
        (RGB (i1, i2, i3)) <> (RGB (n1, n2, n3)) = RGB ((i1 + n1), (i2 +n2), (i3 +n3))

instance Monoid RGB 
    where 
        mempty :: RGB
        mempty = RGB (0,0,0)

--A: Die bei der Monoide funktion gibt es nur eine Verknüpfung der Menge und nicht mehrere
-- deswegen ist nach der Addition keine Subtraktion mehr möglich

--3 (a, b, d)
--a

data Triple a = Triple a a a deriving Eq

instance (Show a) => Show (Triple a) 
    where
        show :: Show a => Triple a -> String
        show (Triple a b c) = "Triple: " ++ show a ++ " " ++ show b ++ " " ++ show c

--b
tfst :: Show a => Triple a -> String
tfst (Triple a b c) = show a

tsnd :: Show a => Triple a -> String
tsnd (Triple a b c) = show b

ttrd :: Show a => Triple a -> String
ttrd (Triple a b c) = show c

triple = Triple 1 2 3 

--d

instance Functor Triple
    where 
        fmap  :: (a -> b) -> Triple a -> Triple b
        fmap f (Triple a b c) = Triple (f a) (f b) (f c) 

data DT k v = Empty | Leaf v | Node (k -> Bool) (DT k v) (DT k v)

main = do
    putStr "Hello"
    putStrLn "World!"