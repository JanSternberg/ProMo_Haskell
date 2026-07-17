import Data.Char

--Aufgabe 1
main :: IO ()
main = do
    input <- readFile("one-hit-wonder.txt")
    putStrLn "Waehlen sie einen Gesangstil: "
    stil <- getLine
    putStrLn "Wie ist Ihr Name? "
    name <- getLine
    let new_song = change name input
    let input2 = sing stil new_song
    putStrLn "Hier ist Ihr Lied: "
    putStrLn input2

--b
sing :: String -> String -> String
sing stil text = 
    if map toLower stil == "leise" then map toLower text 
                    else map toUpper text


--c
change :: String -> String -> String
change name input = update name (words input) []
    where 
        update :: String -> [String] -> [String] -> String
        update name [] acc = unwords acc
        update name (x:xs) acc
                    | "Macarena" == x = update name xs (acc ++ [name])
                    | otherwise = update name xs (acc ++ [x])


--Aufgabe2
--a

main' = do
    putStr "Deutsches Wort: "
    dw <- getLine
    putStrLn ""
    putStr "Bairisches Wort: "
    bw <- getLine
    putStrLn ""
    if dw == "" 
        then do putStrLn "Auf wiedersehen" 
        else do putStrLn ("'" ++ dw ++ "'" ++ " heisst auf Bairisch " ++ "'" ++bw ++ "'")
                let a = "'"
                let write = "(" ++ a ++ dw ++ a ++ "," ++ a ++ bw ++ a ++ ")" 
                appendFile ("./woerterbuch.txt") (write ++ "\n")
                main'