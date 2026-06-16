-- Übungsblatt 4: Rekursion II
-- Aufgabe 1

palindrom :: (Eq a) => [a] -> Bool
palindrom []    = True
palindrom [_]   = True
palindrom (x:xs)    | x == last xs = palindrom (init xs)
                        | otherwise = False


-- Aufgabe 2
sieve' :: [Integer] -> [Integer]
sieve' []       = [] 
sieve' (x:xs)   = x: sieve' [y | y <- xs, y `mod` x /= 0 ]

-- Aufgabe 3

quicksort :: [Integer] -> [Integer]
quicksort  []      =   []
quicksort (x:xs)   = smallerSorted ++ [x] ++ biggerSorted
    where   smallerSorted   = quicksort [a | a <- xs, a <= x]
            biggerSorted    = quicksort [a | a <- xs, a > x ]

-- Aufgabe 4
{-

-- a
- Überlauf
- alle Geraden Zahlen (positiv)
- alle ungerade Zahlen (größer als 9)

--b
Suche: a) nicht beenden, erklären warum. b) wann abbricht
- die Suche beendet nie, weil wir die Liste nicht kürzen.
es würde abbrechen wenn der speicher voll ist 

--c
- Abgeschlossenheit (Für alle Werte A' = N0 bleiben die Werte in A')
- Definiertheit (Funktion ist für alle positiven Zahlen und Fälle definiert)
- Abstiegsfunktion -> alles gegeben

--d
A' = {}

    - Abgeschlossenheit: Wir bleiben in A'
- Definiertheit: für alle Fälle N0 sind fälle definiert
- Abstiegsfunktion: Zahlen werden weniger in der Liste (immer nur Tail wird weitergegeben)
-}