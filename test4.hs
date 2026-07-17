repeatUntil :: Monad m => (a -> Bool) -> m a -> m ()
repeatUntil bedingung aktion = do
    wert <- aktion                     -- 1. Führe die Aktion aus und hole den Wert heraus
    if bedingung wert                  -- 2. Prüfe den Wert mit dem Prädikat
        then return ()                 -- 3. Wenn True: Fertig! Gib das leere Ergebnis () zurück
        else repeatUntil bedingung aktion -- 4. Wenn False: Starte die Schleife rekursiv von vorn


askNumber :: IO Int
askNumber = do
        putStr " Rate eine Zahl! "
        input <- getLine
        let zahl = read input :: Int
        return zahl

game :: IO ()
game = do
        repeatUntil (==42) askNumber
        putStrLn    "Richtig geraten!"
        


