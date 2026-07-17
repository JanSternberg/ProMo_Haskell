--Aufgabe 1

data Liste a = Nil | Cons a (Liste a) deriving Show

--b
instance Functor Liste
    where
        fmap :: (a -> b) -> Liste a -> Liste b
        fmap f Nil              = Nil
        fmap f (Cons x xs)    = Cons (f x) (fmap f xs)

negateFunctor :: (Functor f, Num b) => f b -> f b 
negateFunctor xs = fmap negate xs 


--c
instance Applicative Liste
    where 
        pure :: a -> Liste a
        pure a = Cons a (pure a)

        --(<*>) :: Liste a -> Liste a -> Liste a
        (<*>) :: Liste (a -> b) -> Liste a -> Liste b
        _   <*> Nil             = Nil
        Nil <*> _               = Nil
        (Cons a as) <*> (Cons b bs) = Cons (a b) (as <*> bs)



--zipWith' :: Liste (a -> b) -> Liste a -> Liste a -> Liste b
--zipWith' f c1 Nil = Nil
--zipWith' f Nil c2 = Nil
zipWith' :: (a -> b -> c) -> Liste a -> Liste b -> Liste c
zipWith' f c1 c2 = f <$> c1 <*> c2 



--Aufgabe 2
--a
type Money = Int
type Account = (Money, Money)

--b
withdraw :: Money -> Account -> Maybe Account
withdraw m (d,c) = if d >= c 
                    then Just (d+m,c) 
                    else Nothing

deposit :: Money -> Account -> Maybe Account
deposit m (d,c) = Just (d,c+m)

main :: Maybe Account
main = do 
    start <- return (0,0)
    op1 <- deposit (150 * 10^6) start
    op2 <- withdraw (100 * 10^6) op1
    return op2

--Aufgabe3

data Box x = Empty String | Full x

--b
instance Functor Box
    where
        fmap :: (a -> b) -> Box a -> Box b
        fmap _ (Empty a) = Empty a
        fmap f (Full x)  = Full (f x)

instance Applicative Box
    where
        pure :: x -> Box x
        pure x = Full x

        (<*>) :: Box (a -> b) -> Box a -> Box b
        Full f  <*> Full a     = Full (f a)
        Empty f <*> Full a     = Empty f
        Full  f <*> Empty a    = Empty a

instance Monad Box
    where
        return :: x -> m x
        return = pure 

        (>>=) :: Box a -> (a -> Box b) -> Box b
        (Empty l) >>= _  = Empty l
        (Full o) >>= f   = f o




        

