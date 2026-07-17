data Leaf a = Leer' | L a deriving (Show)

data Node a = Leer | N (Leaf a) (Leaf a)

instance (Show a) => Show (Node a) 
    where
        show (N a b) = "Der Baum besteht aus: " ++ show a ++ " und " ++ show b
        show Leer    = "Leerer Baum"



n1 = N (L 1) (L 2)



data Person = P {
    name :: String,
    alter:: Int
}

instance Show Person
    where 
        show :: Person -> String
        show (P n a) = "Name: " ++ n ++ " Alter: " ++ show n 
    
data Tier a = T a

type Jan = String

newtype Marc = M Double deriving Show

instance Show (Tier a) => Show (a)
    where 