-- Aufgabe 1 Notenstufen

note :: Double -> (Integer, String)

note x
    | x < 100/2     = (5, "nicht ausreichend")
    | x < 50+12.5   = (4, "ausreichend")
    | x < 50+25     = (3, "ausreichend")
    | x < 50+37.5   = (2, "gut")
    | otherwise     = (1, "sehr gut")


-- Aufgabe 2 Steuerberechnung

tax :: Double -> Double
tax x 
    | x <= 10000   = 0.00
    | x <= 30000   = 10.00
    | x <= 70000   = 20.00
    | otherwise    = 30.00


-- gedachte Implementierung

tax' :: Double -> String
tax' x
    | x <= 10000    = format 0.00 x
    | x <= 30000    = tax' 10000 ++ ", " ++ format 10.00 (x-10000)
    | x <= 70000    = tax' 30000 ++ ", " ++ format 20.00 (x-30000)
    | otherwise     = tax' 70000 ++ ", " ++ format 30.00 (x-70000)
    where
        format prozent betrag = show prozent ++ "% auf `€` " ++ show betrag


-- Aufgabe 3 Substitutionsmodell
{- 

a) lol ja sollte funktionieren... für die funktion baz 4 (also 5) am ende der liste [9, 12,18] ein

b) gibt eine liste mit allen geraden zahlen zurück

c) erst (foo : gibt eine liste mit geraden zahlen zurück dannwird an diese liste einfach am ende eine 18 angehängt

-}


-- Aufgabe 4 Rekursion mit Listen

--a)
lenght' :: [a] -> Int
length' [] = 0
lenght' (x:xs) = 1 + lenght' xs

lenght'' list = len list 0
    where len [] acc = acc
          len (x:xs) acc = len xs (1 + acc)

--b)
reverse' :: [a] -> [a]
reverse' [] = []
reverse' (x:xs) = reverse' xs ++ [x]

reverse'' :: [a] -> [a]
reverse'' list = rev list []
    where   rev [] acc = acc
            rev (x:xs) acc = rev xs (x:acc)


--c)
maximum' :: (Ord a) => [a] -> a
maximum' [] = error "empty list"
maximum' [x] = x
maximum' (x:y:xs)   | x >= y     = maximum' (x:xs) 
                    | otherwise = maximum' (x:xs)


maximum''' [] = error "empty list"
maximum''' [x] = x
maximum''' (x:xs) = if x > maximum''' xs then x else maximum''' [x]


--d)

take' :: Int -> [a] -> [a]
take' n [] = []
take' 0 _ = []
take' n (x:xs) = x : take' (n-1) xs


take'' z [] = []
take'' z (x:xs) | z <= 0 = []
                | otherwise = x : take'' (z-1) xs

take''' z xs = tk z xs []
    where   tk z [] acc = acc
            tk z (x:xs) acc | z <= 0 = acc
                            | otherwise = tk (z-1) xs (acc ++ [x] )

