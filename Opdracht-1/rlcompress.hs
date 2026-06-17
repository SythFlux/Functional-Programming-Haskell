module Main where

import System.Environment (getArgs)
-- group plaatst opeenvolgende, gelijke tekens bij elkaar in een groepje
import Data.List (group)

-- Het run-length algoritme: comprimeer een String.
-- aaabbc wordt 3a2bc
-- een groepje van 1 teken schrijven we zonder getal, want 1c is langer dan c
compress :: String -> String
compress tekst = concatMap codeerGroep (group tekst)
  where
    codeerGroep groep
      -- één teken schrijf alleen het teken
      | length groep == 1 = [head groep]
      -- meerdere tekens schrijf het aantal gevolgd door het teken
      | otherwise         = show (length groep) ++ [head groep]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [invoer, doel] -> do
      -- lees de tekst en comprimeer deze
      tekst <- readFile invoer
      let gecomprimeerd = compress tekst
      writeFile doel gecomprimeerd
      -- bereken de compressiefactor kleiner = beter
      let origineel = length tekst
          nieuw     = length gecomprimeerd
          factor    = nieuw * 100 `div` origineel
      putStrLn ("length of " ++ invoer ++ ": " ++ show origineel ++ " characters")
      putStrLn ("length of compressed file " ++ doel ++ ": " ++ show nieuw ++ " characters")
      putStrLn ("factor: " ++ show nieuw ++ "/" ++ show origineel ++ "*100=" ++ show factor ++ "%")
      putStrLn "done..."
    _ -> putStrLn "gebruik: rlcompress <invoerbestand> <doelbestand>"


-- ghc rlcompress.hs
-- ./rlcompress.exe sorted.txt compressed.txt
