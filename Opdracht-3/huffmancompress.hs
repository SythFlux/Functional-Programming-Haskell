module Main where

import System.Environment (getArgs)
-- alle Huffman-logica zit in de gedeelde module Huffman.hs
import Huffman (tel, bouwBoom, encode)

main :: IO ()
main = do
  args <- getArgs
  case args of
    -- drie argumenten: invoer, het gecomprimeerde bestand en het boombestand
    [invoer, gecomprimeerd, boomBestand] -> do
      tekst <- readFile invoer
      -- bouw de boom en comprimeer de tekst tot een rij bits (0'en en 1'en)
      let boom = bouwBoom (tel tekst)
          bits = encode boom tekst
      -- schrijf de bits weg, en de boom (geserializeerd) in een apart bestand
      writeFile gecomprimeerd bits
      writeFile boomBestand (show boom)
      -- bereken de compressiefactor: elke letter was oorspronkelijk 8 bits
      let aantalChars   = length tekst
          origineleBits = aantalChars * 8
          nieuweBits    = length bits
          factor        = nieuweBits * 100 `div` origineleBits
      putStrLn ("length of " ++ invoer ++ ": " ++ show aantalChars ++ " characters, " ++ show origineleBits ++ " bits.")
      putStrLn ("length of compressed file " ++ gecomprimeerd ++ ": " ++ show nieuweBits ++ " bits.")
      putStrLn ("factor: " ++ show nieuweBits ++ "/" ++ show origineleBits ++ "*100=" ++ show factor ++ "%")
      putStrLn ("file " ++ gecomprimeerd ++ " written to disk...")
      putStrLn ("file " ++ boomBestand ++ " written to disk...")
      putStrLn "done..."
    _ -> putStrLn "gebruik: huffmancompress <invoer> <gecomprimeerd> <boom>"
