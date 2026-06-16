--Uebungsblatt 7
--Aufgabe 1

--a
elem' :: (Eq a) => a -> [a] -> Bool 
elem' a liste = foldl (\acc x -> a == x || acc ) False liste

--b
all' :: (a -> Bool) -> [a] -> Bool
all' bedingung list = foldl (\acc x -> bedingung x || acc ) False list


{-
verstehe ich nicht--> wieso geht das nicht!
-}
all'' x = foldr (\y acc -> x y && acc) True



--c 
reverse' :: [a] -> [a]
reverse' list = foldl (\acc x -> x : acc) [] list

--d
takeWhile' :: (a -> Bool) -> [a] -> [a]
takeWhile' bedingung list = foldr (\x acc -> if bedingung x then x : acc else []) [] list  


--Aufgabe 2
{-
(a) 
foo x = x * 4
foo = (*4)

foo x = x *4 + x /2 
foo = (*4) . (/ 2)

(b) 
foo x = bar (bar x)
foo = bar . bar

(c) 
foo x y = (y, x)
foo = flip (,)

(d) 
foo x = x `mod` 2 == 1
foo = (1==) . (`mod` 2)


(e) 
foo x   = sqrt (5 * (sum (take x [1..50])))
foo     = sqrt . (*5) . sum $ flip take [1..50]


(f) 
foo (x:_) = "River" ++ [x] ++ "Plate"
foo = ("River" ++) . (:"Plate") . head

-}

-- Aufgabe 3
--a
loesungA :: Integer
loesungA = sum . takeWhile (< 10000) . filter odd $ (map (^2) [1..])

--b


-- Aufgabe 4
--a
{-
1.      7
2.      2
3.      True
-}

--b
roundToNearestTenth :: Double -> Double
roundToNearestTenth x = fromIntegral (round (x *10)) / 10

roundToNearestNth :: Double -> Int -> Double
roundToNearestNth x n = fromIntegral (round (x *10^n)) / 10^n

--roundToNearestNth :: Int -> Double -> Double


--c
--roundToNearestTenth x   = fromIntegral (round (x *10)) / 10
--roundToNearestTenth     = fromIntegral . round . (+10) $ (/10)
----c
--roundToNearestTenth x   = fromIntegral (round (x *10)) / 10
--roundToNearestTenth     = (/ 10) . fromIntegral . round . (+10)