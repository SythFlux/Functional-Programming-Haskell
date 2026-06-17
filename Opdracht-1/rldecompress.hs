module Main where

import System.Environment (getArgs)
-- isDigit controleert of een teken een cijfer is
import Data.Char (isDigit)

-- Decomprimeer een run-length gecodeerde String.
-- Voorbeeld: "3a2bc" wordt weer "aaabbc"
-- Let op: hierdoor mag de originele tekst GEEN cijfers bevatten,
-- anders kan het programma de cijfers niet onderscheiden van de aantallen.
decompress :: String -> String
decompress [] = []
decompress tekst =
  -- splits de String in de cijfers vooraan en de rest
  let (cijfers, rest) = span isDigit tekst
  in case rest of
       -- geen teken meer over 
       []       -> []
       -- het eerste teken na de cijfers is het te herhalen symbool
       (c:rest') ->
         -- geen cijfers gevonden dan is het aantal 1
         let aantal = if null cijfers then 1 else read cijfers
         in replicate aantal c ++ decompress rest'

main :: IO ()
main = do
  args <- getArgs
  case args of
    [invoer, doel] -> do
      tekst <- readFile invoer
      writeFile doel (decompress tekst)
      putStrLn "done..."
    _ -> putStrLn "gebruik: rldecompress <invoerbestand> <doelbestand>"

-- ghc rldecompress.hs
-- ./rldecompress.exe compressed.txt sorted.txt
