module Main where

-- getArgs haalt de argumenten op die je op de commandline meegeeft
import System.Environment (getArgs)
-- sort sorteert een lijst en een String is een lijst van Char
import Data.List (sort)

main :: IO ()
main = do
  -- haal de commandline-argumenten op in een lijst
  args <- getArgs
  case args of
    -- we verwachten twee argumenten: het invoerbestand en het doelbestand
    [invoer, doel] -> do
      -- lees de inhoud van het invoerbestand in een String
      tekst <- readFile invoer
      -- sorteer alle letters en schrijf het resultaat naar het doelbestand
      writeFile doel (sort tekst)
      putStrLn "done..."
    -- verkeerd aantal argumenten: laat zien hoe je het programma gebruikt
    _ -> putStrLn "gebruik: sortfile <invoerbestand> <doelbestand>"

-- ghc sortfile.hs
-- ./sortfile.exe text.txt sorted.txt
