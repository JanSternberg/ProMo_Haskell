import Prelude hiding (length)
-- Übungsblatt 3 
-- Aufgabe 1
note :: Double -> (Integer, String)
note x  | x < 50                    = (5, "nicht ausreichend")
        | x <= 50 + 12.5            = (4, "ausreichend")
        | x <= 50 + 12.5*2          = (3, "befriedigend")
        | x <= 50 + 12.5*3          = (2, "gut")
        | otherwise                 = (1, "sehr gut")        


-- Aufgabe 2

tax :: Double -> Double 
tax x 
        | x <=  10_000 = 0
        | x <=  30_000 = (x-10_000)*0.1 + tax 10_000
        | x <=  70_000 = (x-30_000)*0.2 + tax 30_000
        | otherwise    = (x-70_000)*0.3 + tax 70_000

-- Aufgabe 3

{-
a)  [9,12,18,5]

b)  [12,18]

c)  [12,18]
-}

-- Aufgabe 4
--a
length :: [a] -> Int 
length [] = 0
length (x:xs) = 1 + length xs

length' :: [a] -> Int -> Int
length' [] acc = acc
length' (x:xs) acc = length' xs (1 + acc)

--b
reverse' :: [a] -> [a]
reverse' [] = []
reverse' (x:xs) =  reverse' xs ++ [x]

reverse'' :: [a] -> [a]
reverse'' list = rev list []
        where   rev [] acc      = acc
                rev (x:xs) acc  = rev xs (x:acc)

--c 
maximum' :: Ord a => [a] -> a
maximum' []         = error "Leere Liste hat kein Maximum" 
maximum' [x]        = x
maximum' (x:y:xs)   = if x > y then maximum' (x:xs) else maximum' (y:xs)


maximum'' :: Ord a => [a] -> a
maximum'' []    = error "Leere Liste"
maximum'' [x]   = x
maximum'' (x:y:xs)      | x > y = maximum'' (x:xs)
                        | otherwise = maximum'' (y:xs)

--d

take' :: (Num a, Eq a) => a -> [b] -> [b]
take' 0 _       = []
take' _ []      = []
take' a (x:xs)  = x: take' (a-1) xs

take'' :: (Num a, Eq a) => a -> [b] -> [b]
take'' a (x:xs) | a == 0 = []
                | otherwise = x: take'' (a-1) xs

take''' :: (Num a, Eq a) => a -> [b] -> [b] -> [b]
take''' 0 _     acc = acc
take''' _ []     acc = acc
take''' a (x:xs) acc = take''' (a-1) xs (x:acc)

