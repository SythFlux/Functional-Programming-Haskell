module Main where

import System.Environment (getArgs)
import Huffman (HuffTree, decode)

main :: IO ()
main = do
  args <- getArgs
  case args of
    -- drie argumenten: het gecomprimeerde bestand, het doelbestand en het boombestand
    [gecomprimeerd, doel, boomBestand] -> do
      bits      <- readFile gecomprimeerd
      boomTekst <- readFile boomBestand
      -- lees de boom terug met read en decomprimeer de bits ermee
      let boom  = read boomTekst :: HuffTree
          tekst = decode boom bits
      writeFile doel tekst
      putStrLn ("length of decompressed file: " ++ show (length tekst) ++ " characters, " ++ show (length tekst * 8) ++ " bits.")
      putStrLn ("file " ++ doel ++ " written to disk...")
      putStrLn "done..."
    _ -> putStrLn "gebruik: huffmandecompress <gecomprimeerd> <doel> <boom>"
