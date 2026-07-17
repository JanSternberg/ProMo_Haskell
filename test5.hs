data Tree a = Empty | Node a (Tree a) (Tree a) deriving (Show, Eq)

instance Num a => Semigroup (Tree a)
    where
        (<>) :: Tree a -> Tree a -> Tree a
        Empty <> t2                     = t2
        t1    <> Empty                  = t1
        (Node m l r) <> (Node m1 l1 r1) = Node (m + m1) (l <> l1) (r <> r1)

instance Num a => Monoid (Tree a)
    where
        mempty :: Tree a
        mempty = Empty

combineLeft :: Eq a => Tree a -> Tree a -> Tree a
combineLeft Empty t2        = t2
combineLeft t1 Empty        = t1 
combineLeft (Node m l r) (Node m1 l1 r1) 
    | l == Empty = Node m (Node m1 l1 r1) r
    | r == Empty = Node m l (Node m1 l1 r1)
    | otherwise  = Node m (combineLeft l (Node m1 l1 r1)) r



tree1 = Node 1 (Node 2 Empty Empty) (Node 3 Empty Empty)
tree2 = Node 4 Empty Empty


