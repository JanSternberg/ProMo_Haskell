-- Uebungsblatt9
-- Aufgabe 1
--a)

data BinTree a = Empty | Node a (BinTree a) (BinTree a) deriving Show

leaf :: a -> BinTree a
leaf x = Node x Empty Empty

{-
            6
        5       8
    1     3  |9   12

BinTree (Node 6 (Node 5 1 3) (Node 8 9 12))


--a2)
                    6
                1        8
                   3         12
                      5    9

-}

--b
nodes :: Num a => BinTree b -> a
nodes Empty          = 0
nodes (Node _ l r)            = 1 + nodes l + nodes r

--c
search :: Ord a => a -> BinTree a -> Bool
search a Empty = False
search a (Node m l r) 
                        |  a == m = True
                        |  a >  m = search a r
                        |  a <  m = search a l


-- d
expand :: Ord a => a -> BinTree a -> BinTree a
expand a Empty          = Node a Empty Empty
expand a (Node m l r)   
                        | a == m    = (Node m l r)
                        | a < m     = Node m (expand a l) r
                        | a > m     = Node m l (expand a r)

-- e
findMin :: Ord a => BinTree a -> Maybe a
findMin Empty                   = Nothing
findMin (Node m Empty Empty)    = Just m
findMin (Node _ l     _)        = findMin l


findMax :: Ord a => BinTree a -> Maybe a
findMax Empty                   = Nothing
findMax (Node m Empty Empty)    = Just m
findMax (Node _ _     r)        = findMax r


-- f
isBST :: Ord a => BinTree a -> Bool



-- Aufgabe 2
-- a
data Term a = Konstante a
                            | Plus  (Term a)     (Term a)                            | Minus (Term a)    (Term a)
                            | Minus (Term a)     (Term a)
                            | Divison (Term a)     (Term a)
                            | Multiply (Term a)     (Term a)
                            deriving Show


-- b

                            