data Tree a = Empty | Node a (Tree a) (Tree a) deriving (Show, Eq)

instance Eq a => Semigroup (Tree a)
    where
        (<>) :: Tree a -> Tree a -> Tree a
        Empty <> t2     = t2
        t1    <> Empty  = t1
        (Node a b c) <> (Node m l r)
            | b == Empty = Node a (Node m l r) c
            | c == Empty = Node a b (Node m l r)
            | otherwise = Node a (b <> (Node m l r)) c


instance Eq a => Monoid (Tree a) 
    where
        mempty :: Tree a
        mempty = Empty 

instance Functor Tree
    where
        fmap :: (a -> b) -> Tree a -> Tree b
        fmap f Empty    = Empty
        fmap f (Node m l r) = Node (f m) (fmap f l) (fmap f r)

instance Foldable Tree
    where
        foldMap :: Monoid m => (a -> m) -> Tree a -> m
        foldMap _ Empty        = mempty
        foldMap f (Node m l r) = f m <> (foldMap f l) <> (foldMap f r)

instance Applicative Tree
    where 
        pure :: a -> Tree a
        pure x = Node x (pure x) (pure x)

        (<*>) :: Tree (a -> b) -> Tree a -> Tree b
        Empty <*> t2        = Empty
        t1    <*> Empty     = Empty
        (Node a b c) <*> (Node m l r)  = Node (a m) (b <*> l) (c <*> r)

instance Monad Tree
    where 
        return :: a -> Tree a
        return = pure

        (>>=) :: Tree a -> (a -> Tree b) -> Tree b
        Empty           >>= _ = Empty


{-
Semigroup       : wie vereine ich zwei Objekte miteinander
Monoid          : das Element hat auch einen leeren Wert -> mempty
Functor fmap    : wenn ich eine Funktion habe und die auf ein Objekt anwenden will
Foldable foldMap: wenn ich ein eine Funktion habe und ein Objekt. Wie wende ich die Funktion auf alle Werte an und bekomme einen Wert raus
-}