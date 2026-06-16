module Main where

import System.Environment (getArgs)

-- De Huffman-boom (zelfde datatype als in huffmancompress, zodat read werkt)
data HuffTree = Leaf Int Char
              | Branch Int HuffTree HuffTree
              deriving (Show, Read)

-- Decomprimeren: loop met de bits door de boom.
-- Een '0' gaat naar links, een '1' naar rechts; kom je bij een blad,
-- dan heb je een letter gevonden en begin je weer bovenaan de boom.
decode :: HuffTree -> String -> String
-- speciaal geval: boom is één blad, dus elke bit is dezelfde letter
decode (Leaf _ c) bits = replicate (length bits) c
decode boom alleBits = loop boom alleBits
  where
    loop (Leaf _ c) rest =
      c : if null rest then [] else loop boom rest
    loop (Branch _ links rechts) (b:bs)
      | b == '0'  = loop links bs
      | otherwise = loop rechts bs
    loop (Branch _ _ _) [] = []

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

-- ghc huffmandecompress.hs
-- .\huffmandecompress.exe compressed.txt decompressed.txt tree.txt