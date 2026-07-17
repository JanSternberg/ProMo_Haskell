

productNonZero :: [Int] -> Int
productNonZero [] = 1
productNonZero (x:xs) 
    | x /= 0 = x *  productNonZero xs
    | otherwise = productNonZero xs

productNonZero' :: [Int] -> Int
productNonZero' xs = calculate xs 1
    where 
        calculate :: [Int] -> Int -> Int
        calculate [] acc     = acc
        calculate (x:xs) acc 
            | x /= 0 = calculate xs (x*acc)
            | otherwise = calculate xs acc


productNonZero'' :: [Int] -> Int
productNonZero''  = product . filter (/= 0)

data WTree a = Empty | Node (WTree a) a Int (WTree a) deriving Eq

sumWeights :: WTree a -> Int
sumWeights Empty        = 0
sumWeights (Node m l w r) =  w + sumWeights m + sumWeights r

instance Foldable WTree where
    foldMap :: Monoid m => (a -> m) -> WTree a -> m
    foldMap f Empty = mempty
    foldMap f (Node l m w r) 
        | w > 0 = foldMap f l <> f m <> foldMap f r
        | otherwise = foldMap f l <> foldMap f r


--HK 2025
--Aufgabe 4

data Result a = Success a | Failure String

instance Functor Result
    where
        fmap :: (a -> b) -> Result a -> Result b
        fmap f (Success a) = Success (f a)
        fmap f (Failure a) = Failure a

        


