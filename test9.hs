data BinTree a = Empty | Node a (BinTree a) (BinTree a) deriving Show

leaf :: a -> BinTree a
leaf x = Node x Empty Empty

--a 
-- schriftlich
--b
nodes :: Num a => BinTree b -> a
nodes Empty = 0
nodes (Node m l r) = add (Node m l r) 0
    where
        add Empty acc        = acc
        add (Node m l r) acc = 1 + add l acc + add r acc

treeTest1 = Empty
treeTest2 = Node 1 (Node 2 (leaf 3) (leaf 4)) (leaf 3)

--c
search :: Ord a => a -> BinTree a -> Bool
search n Empty = False
search n (Node m l r) 
    | n == m = True
    | n < m = search n l 
    | n > m = search n r
    | otherwise = False

--d
expand :: Ord a => a -> BinTree a -> BinTree a
expand n Empty = leaf n
expand n (Node m l r) 
    | n == m    = Node m l r
    | n > m     = Node m l (expand n r)
    | otherwise = Node m (expand n l) r

--e
findMin :: Ord a => BinTree a -> Maybe a
findMin Empty = Nothing
findMin (Node m Empty Empty) = Just m
findMin (Node m l r)         = findMin l 


findMax :: Ord a => BinTree a -> Maybe a
findMax Empty = Nothing
findMax (Node m Empty Empty) = Just m
findMax (Node m l r)         = findMax r


--f
isBst :: Ord a => BinTree a -> Bool
isBst Empty = True
isBst (Node m Empty Empty) = True
isBst (Node m (Node l l1 r1) (Node r l2 r2)) = if l < m && m > r && isBst (Node l l1 l2) && isBst (Node r l2 r2) then True else False


--Aufgabe 2
--a
data BinOp = Plus | Minus | Multiply | Division deriving Show

data UnOp = Negate deriving Show 
data Term a = T a 
            | BinTerm BinOp (Term a) (Term a) 
            | UnTerm UnOp (Term a) deriving Show

--b 
eval :: Integral a => Term a -> a
eval (T a) = a
eval (BinTerm Plus      t1 t2) = eval t1 + eval t2
eval (BinTerm Minus     t1 t2) = eval t1 - eval t2
eval (BinTerm Multiply  t1 t2) = eval t1 * eval t2
eval (BinTerm Division  t1 t2) = eval t1 `div` eval t2
eval (UnTerm Negate t)         = - (eval t)

test'   = BinTerm Plus (T 1) (T 2)
test''  = T 1
test''' = BinTerm Plus (BinTerm Minus (T 3) (T 2)) (BinTerm Multiply (T 2) (T 3))
test'''' = BinTerm Plus (BinTerm Minus (UnTerm Negate (T 3)) (T 2)) (BinTerm Multiply (T 2) (T 3))

-- Aufgabe 3

sumBT :: Num a => BinTree a -> a
sumBT Empty = 0
sumBT (Node x l r) = x + sumBT l + sumBT r

Terminierungsgrundlage: Wir beziehen uns auf eine Menge A' aus einer Grundmenge A welche auf die Zahlen der ganzen Zahlen 
definiert ist und somit ist die Teilmenge A' aus A eine endliche Menge der natürlichen Zahlen.

Abgeschlossenheit: In der Funktion sumBt wird definiert das wenn das Objekt Empty ist, wir die Zahl 0 aufrufen, welche
das neutrale Element aus der Menge A' darstellt und somit terminiert falls diese Zahl aufgerufen wird
in sumBT (Node x l r) rufen wir rekursiv die vorherigen Zahlen aus der davor definierten Teilmenge A' auf wodurch wir uns nicht
außerhalb des Geltungsbereichs von A' aufhalten und diesem auch nicht entfliehen durch abstrakte definitionen oder Zahlen 
außerhalb dieses Zahlenbereichs.

Definiertheit: Für jeden Fall der Zahlenmenge aus A' ist ein Fall definiert, für den die Funktion
terminiert Die Rekursive Funktion summiert alle Zahlen miteinander und ruft sich dabei nur selbst auf.
Da der Binäre Baum aus der Teilmenge A' definiert ist und wie in der Terminierungsgrundlage endlich ist, ist die
Defniniertheit gegeben.


Abstiegsfunktion: Für den fall sumBT muss nichts definiert werden, da es für einen Fall definiert ist, 
dass der Leaf leer ist, wodurch wir einen Wert zurückbekommen der für diesen Fall eine Zahl zurückgibt und die Funktion in sich Terminiert.
Für die FUnktion sumBT (Node x l r) = ... wird der Wert des Knotens addiert mit den Werten des linken Baumes und der Summe des rechten Baumes.
Da beide rekursiven Funktionen in einem endlichen Baum nach oben wandern und sich selbst Terminieren, wenn ein Leaf = Empty ist, ist die Abstiegsfunktion gegeben.
Sie rufen bei endlichen Bäumen keine undendlichen Funktionen auf und können sich nicht in schleifen verhängen und durch die erste FUnktion Leaf = Empty ist
die Terminiertheit bei einem leeren leaf gegeben ! m(x) > m(y)


