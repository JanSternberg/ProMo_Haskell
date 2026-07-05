--Uebungsblatt 10
-- Aufgabe 1

--a
import System.IO 
import Data.Char (toUpper, toLower)

--readFile :: FilePath -> IO String
--readFile woerterbuch = "woerterbuch.txt"

aufgabe_a :: IO ()
aufgabe_a = do
    handle <- openFile "woerterbuch.txt" ReadMode
    contents <- hGetContents handle
    
    let zeilen = lines contents
    let woerterliste = f zeilen
    
    print woerterliste
    hClose handle

f :: [String] -> [(String, String)]
f = map read

--b
--sing :: String -> String -> String
--sing pass

song :: [String] -> [String]
song = id

aufgabeB :: IO ()
aufgabeB = do
    putStr "Wählen sie einen Gesang stil aus: "
    x <- getLine

    handle <- openFile "one-hit-wonder.txt" ReadMode
    contents <- hGetContents handle

    let text = if x == "laut"
                    then map toUpper contents
                    else map toLower contents
    
    let zeilen = lines text
    let songs = song zeilen

    print songs
    hClose handle

-- c
change :: String -> String -> String
change songText name =  unwords (changed_song woerter name []) 
    where
        woerter = words songText 
        changed_song []     _    acc = acc
        changed_song (x:xs) name acc  
            | x == "Macarena" =  changed_song xs name (name : acc ++ [name]) 
            | otherwise = changed_song xs name (acc ++ [x])




aufgabeC :: IO ()
aufgabeC = do
    putStr "Wählen sie einen Gesang stil aus: "
    x <- getLine

    putStr "Wie heißen Sie?: "
    y <- getLine

    handle <- openFile "one-hit-wonder.txt" ReadMode
    oldContents <- hGetContents handle
    
    let contents = change oldContents y

    let text = if x == "laut"
                    then map toUpper contents
                    else map toLower contents
    
    let zeilen = lines text
    print zeilen
    let songs = song zeilen

    print songs
    hClose handle


--Aufgabe 2

search :: [(String,String)] -> String -> String
search [] deutschesWort = error ("Das Wort:" ++ deutschesWort ++ "ist nicht bekannt")
search list deutschesWort = loopthrough list
    where
        loopthrough []      = error "Word not found"
        loopthrough (x:xs)  = touple x 
            where 
                touple (a,b)
                    | a == deutschesWort = b
                    | otherwise = loopthrough xs


translator :: IO ()
translator = do
    putStr "Deutesches Wort: "
    deutschesWort <- getLine
    if deutschesWort == ""
        then putStrLn "Auf wiedersehen!"
        else do    
            handle <- openFile "woerterbuch.txt" ReadMode
            contents <- hGetContents handle
        
            let woerterbuchListe = map read (lines contents) :: [(String, String)]
            let übersetzer = search woerterbuchListe deutschesWort

            hClose handle 
            putStrLn ("Bairisches Wort: " ++ übersetzer)
            putStrLn ("'" ++ deutschesWort ++ "'" ++ " heisst auf Bairisch " ++ "'" ++ übersetzer ++ "'")

            let content = show (deutschesWort, übersetzer)

            writeHandle <- openFile "woerterbuch.txt" AppendMode

            hPutStrLn writeHandle content

            hClose writeHandle

            translator

