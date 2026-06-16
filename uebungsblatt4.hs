-- Aufgabe 1

isPalindrome :: String -> Bool
isPalindrome [] = True
isPalindrome [_] = True
isPalindrome xs = (head xs == last xs) && isPalindrome (init (tail xs))


-- Aufgabe 2
-- Precondition: n >= 0
sieve :: Integer -> [Integer]
sieve n = sieve' [2..n]
sieve' :: [Integer] -> [Integer]
sieve' [] = []
sieve' (x:xs) = x : sieve' [y | y <- xs, y `mod` x /= 0]

-- Aufgabe 3
quicksort :: [Integer] -> [Integer]
quicksort [] = []
quicksort (x:xs) = smallerSorted ++ [x] ++ biggerSorted
    where   smallerSorted = quicksort [a | a <- xs, a <= x]
            biggerSorted = quicksort [a | a <- xs, a > x]


-- Aufgabe 4

-- a
f :: Int -> Int
f 0 = 1
f 9 = 10
f n = n * f (n - 2)

--b 
g :: [Int] -> Int
g xs = gg xs 0
    where gg xs acc | null xs = acc
                    | otherwise = gg xs (2 * head xs + acc)

--c

summation :: Int -> Int
summation 0 = 0
summation n = n + summation (n - 1)


--d 

maximal :: [Int] -> Int
maximal (x:xs) = max' x xs
    where   max' cmax [] = cmax
            max' cmax (x:xs)| x > cmax = max' x xs
                            | otherwise = max' cmax xs
