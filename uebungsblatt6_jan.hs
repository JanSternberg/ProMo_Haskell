-- Uebungsblatt 6
-- Aufgabe1

data Rolle      = Crewmate | Impostor deriving (Show, Eq, Enum)
data Zustand    = Tot | Lebendig deriving (Show, Eq, Enum)
data Farbe      = Blau | Rot | Lila | Gelb | Rosa deriving (Show, Eq, Enum)
type Aktion     = String

data Astronaut = Astronaut
    { 
        benutzername    :: [Char],
        rolle           :: Rolle,
        zustand         :: Zustand,
        aufgaben        :: [Aktion],
        farbe           :: Farbe  
    }

instance Eq Astronaut where
    (Astronaut name1 _ _ _ farbe1) == (Astronaut name2 _ _ _ farbe2) = name1 == name2 && farbe1 == farbe2

instance Show Astronaut where
    show (Astronaut name _ _ _ farbe) = name ++ ":" ++ show farbe

istCrewmate :: Astronaut -> Bool
istCrewmate (Astronaut _ Crewmate _ _ _)    = True
istCrewmate _                               = False 

istImpostor :: Astronaut -> Bool
istImpostor (Astronaut _ Impostor _ _ _)    = True
istImpostor _                               = False

istLebendig :: Astronaut -> Bool
istLebendig (Astronaut _ _ Lebendig _ _)    = True
istLebendig _                               = False

istTot :: Astronaut -> Bool
istTot (Astronaut _ _ Tot _ _ )             = True
istTot _                                    = False

-- Aufgabe 2
data ML a = E | L a (ML a) deriving Show

--a
-- L 1 (L 2 (L 3 (L 4 E)))

--b
myHead :: ML a -> a
myHead E        = error "empty list"
myHead (L x _)  = x 

--c
myAppend :: ML a -> ML a -> ML a
myAppend  E         liste2     = liste2
myAppend (L x rest) liste2     = L x (myAppend rest liste2)

--d
myAdd :: Num a => ML a -> ML a -> ML a
myAdd E     _       = E
myAdd _     E       = E
myAdd (L x rest1) (L y rest2) = L (x + y) (myAdd rest1 rest2)

--e 
myString :: Show a => ML a -> [Char]
myString  E         = ""
myString (L x E)    = show x
myString (L x rest) = show x ++ ", " ++ myString rest

myLess :: (Eq a, Ord a) => ML a -> ML a -> Bool
myLess E    _       = False
myLess _    E       = False
myLess (L x restx) (L y resty)  |   x < y       = myLess restx resty 
                                |   otherwise   = False


-- Aufgabe 3
--a
length' ::  [a] -> Int
length' = foldr (\_ acc -> acc +1) 0

--b 
any' :: (a -> Bool) -> [a] -> Bool
any' bedingung = foldr (\x acc -> bedingung x || acc) False 