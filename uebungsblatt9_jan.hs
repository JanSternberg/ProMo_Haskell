-- Uebungsblatt9
-- Aufgabe 1
--a)

data BinTree a = Empty | Node a (BinTree a) (BinTree a) deriving Show

leaf :: a -> BinTree a
leaf x = Node x Empty Empty

tree :: BinTree Int
tree = Node 6 (Node 3 (leaf 1) (leaf 5)) (Node 9 (leaf 8) (leaf 12))

{-
            6
        5       8
    1     3  |9   12

BinTree (Node 6 (Node 5 1 3) (Node 8 9 12))
BinTree (Node 6 (Node 5 (leaf 1) (leaf 3) (Node 8 (leaf 9) (leaf 12)))


--a2)
                    6
                1        8
                   3         12
                      5    9

-}

--b
nodes :: Num a => BinTree b -> a
nodes Empty          = 0
nodes (Node _ l r)   = 1 + nodes l + nodes r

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
                        | a < m     =  Node m (expand a l)   r
                        | a > m     =  Node m l             (expand a r)

-- e
findMin :: Ord a => BinTree a -> Maybe a
findMin Empty                   = Nothing
findMin (Node m Empty _)    = Just m
findMin (Node _ l     _)        = findMin l


findMax :: Ord a => BinTree a -> Maybe a
findMax Empty                   = Nothing
findMax (Node m _ Empty)    = Just m
findMax (Node _ _     r)        = findMax r


-- f

instance Foldable BinTree where
    foldMap :: Monoid m => (a -> m) -> BinTree a -> m
    foldMap f Empty = mempty
    foldMap f (Node w l r) = f w <> foldMap f l <> foldMap f r

isBST :: Ord a => BinTree a -> Bool
isBST Empty                 = True
isBST (Node m Empty Empty)  = True
isBST (Node m l Empty)      = isBST l && m > maximum l
isBST (Node m Empty r)      = isBST r && m < minimum r
isBST (Node m l r)          = isBST r && isBST l && m > maximum l && m < minimum r




-- Aufgabe 2
-- a
data Op     = Plus | Minus | Times | Division deriving Show
data UnOp   = Negate deriving Show 
data Term a = Konstante a
                            | BinTree Op  (Term a)     (Term a)
                            | UnTerm UnOp (Term a)
                            deriving Show


-- b

eval :: Integral a => Term a -> a
eval (Konstante a)                  = a
eval (BinTree Plus      l r)        = eval l +      eval r
eval (BinTree Minus     l r)        = eval l -      eval r
eval (BinTree Division  l r)        = eval l `div`  eval r
eval (BinTree Times     l r)        = eval l *      eval r
eval (UnTerm Negate t)              = negate (eval t)


-- d
simplify :: Term a -> Term a 
simplify (UnTerm Negate (UnTerm Negate t)) = simplify t
simplify (BinTree Minus l (UnTerm Negate t) ) = (BinTree Plus l t)
simplify (BinTree Plus l (UnTerm Negate t))   = (BinTree Minus l t)



-- Aufgabe 3
sumBT :: Num a => BinTree a -> a
sumBT  Empty         = 0
sumBT (Node x l r)   = x + sumBT l + sumBT r


-- Wichtig für Terminierungsbeweis: Abgeschlossenheit, Definiertheit, Abstiegsfunktion
{-
Definitionsmenge    A  = Menge aller BInärbäume mit numerischen Werten
                    A' = Menge aller endlichen Binärbäume mit numerischen Werten

Abgeschlossenheit: Sicherstellen, dass rekursive Aufrufe innerhalb des definierten Wertebereichs bleiben

Definiertheit: Der Funktionsrumpf muss für alle x <- A' definiert sein
    Vollständigkeit: Durch Pattern Match Empty und (Node x l r) ist ganz A' abgedeckt

    Operationen: + funktioniert da in der Funktion Num a gegeben ist  (Wenn strings, dann würde es nicht gehen !!!Typklasse Num!!!)

Abstiegsfunktion: Wir benötigen m :: A' -> N0  (da wir die funktion nodes nutzen können, ist das neue Node kleiner als das vorherige Node)


-}