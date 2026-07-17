import Prelude hiding (map, sum)

func :: Int -> Int
func x = x * 2

func2 :: Int -> Int
func2 x = func x * 2

stringList :: a -> [a] -> [a]
stringList a xs = a : xs

data Person = P String Int

jan = P2 "Jan" 18

type Name = String

data Person2 = P2 {
    name :: Name,
    alter :: Int
}


instance Show Person2 where
    show (P2 n a) = "Name :" ++ n ++ ", " ++ "Alter: " ++ show a


name' :: Person2 -> String
name' (P2 x _) = x


data List a = End | Node a (List a) deriving Eq

testList = Node 1 (Node 2 (Node 3 (Node 4 End)))

instance Foldable List where
    foldMap :: Monoid m => (a -> m) -> List a -> m
    foldMap _ End           = mempty
    foldMap f (Node x xs)   = f x <> foldMap f xs

map :: (a -> b) -> [a] -> [b]
map _ [] = []
map f (x:xs) = f x : map f xs

times4Pf :: Num a => a -> a
times4Pf a = (*) 4 a

times4Pf' :: Num a => a -> a
times4Pf' = (*) 4

{- 
ergebnis = sum (map (*2) [1..20])
ergebnis' = sum $ map (*2) [1..20]


test''' = (*) 4

calcList xs = sum (map (^2) (filter even xs))
calcList' xs = sum $ map (^2) $ filter even xs
calcList'' = sum . map (^2) . filter even 

-}

newtype Guthaben' = Euro Double deriving (Show, Eq)

instance Semigroup Guthaben'
    where
        (<>) :: Guthaben' -> Guthaben' -> Guthaben'
        (Euro x) <> (Euro y) = Euro (x + y)






data Person' = Empty | P' {
    name'' ::     String,
    alter'' ::    Int
} 

instance Show Person' 
    where
        show (P' n a)   = "Name: " ++ n ++ " " ++ "Alter: " ++ show a
        show Empty      = "Keine Personendaten vorhanden"

jan' = P' "Jan" 18


lisa = P' "Lisa" 18


data Context a = C a 

instance Show a => Show (Context a)
    where
        show :: Show a => Context a -> String
        show (C a) = "Context: " ++ show a


instance Functor Context where
    fmap :: (a->b) -> Context a -> Context b
    fmap f (C x)    = C (f x)





--quick recap

sum :: [Int] -> Int
sum [] = 0
sum ls = summieren ls 0 
    where
        summieren :: [Int] -> Int -> Int
        summieren [] acc        = acc
        summieren (x:xs) acc    = summieren xs (x + acc)

sum' :: [Int] -> Int
sum' [] = 0
sum' (x:xs) = x + sum' xs



data Guthaben a = G a deriving Eq


--Monoid (Menge von Verbindungen mit einem neutralen element mempty)

instance Num a => Monoid (Guthaben a) 
    where
        mempty = (G 0)

--Semigruppen / Halbgruppen
instance Semigroup Guthaben 
    where
        (<>) :: G a -> G a -> G a
        (G a) <> (G b) = G (a+b) 

-- Functoren werten eine Funktion auf ein Element innerhalb eines Kontextx <$>
instance Functor Guthaben
    where
        fmap :: (a -> b) -> Guthaben a -> Guthaben b
        fmap f (G a) = G (f a) 


instance Applikatoren Guthaben 
    where
        (<$>) :: Guthaben (a -> b) -> Guthaben a -> Guthaben b
        G f <$> G a = G (f a)
        pure :: a
        pure a      = G a

data Leaf = Leer' | L a

data Node = Leer | N (Leaf a) (Leaf a)

instance Show Node 
    where
        show (N a b) = "Der Baum besteht aus: " ++ show a ++ " und " ++ show b

n1 = N 1 2




