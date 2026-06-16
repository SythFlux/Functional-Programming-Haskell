module Main where

import System.Environment (getArgs)
import Data.List (sort, group, sortBy)
import Data.Ord (comparing)
import qualified Data.Map as M

-- De Huffman-boom:
-- - een Leaf bevat een gewicht (hoe vaak een letter voorkomt) en de letter
-- - een Branch bevat het opgetelde gewicht en twee deelbomen
data HuffTree = Leaf Int Char
              | Branch Int HuffTree HuffTree
              deriving (Show, Read)

-- het gewicht (aantal voorkomens) van een boom opvragen
gewicht :: HuffTree -> Int
gewicht (Leaf w _)     = w
gewicht (Branch w _ _) = w

-- Stap 1: tel hoe vaak elke letter voorkomt
tel :: String -> [(Char, Int)]
tel tekst = map (\g -> (head g, length g)) (group (sort tekst))

-- Stap 2: bouw de coderingsboom door telkens de twee lichtste bomen samen te voegen
bouwBoom :: [(Char, Int)] -> HuffTree
bouwBoom telling = combineer (map maakBlad telling)
  where
    maakBlad (c, n) = Leaf n c
    combineer [boom] = boom
    combineer bomen =
      let (a:b:rest) = sortBy (comparing gewicht) bomen
          samen      = Branch (gewicht a + gewicht b) a b
      in combineer (samen : rest)

-- Stap 3: stel de codetabel op (letter -> bitpatroon): links = '0', rechts = '1'
codes :: HuffTree -> [(Char, String)]
codes (Leaf _ c) = [(c, "0")]
codes boom = loop boom ""
  where
    loop (Leaf _ c) pad              = [(c, pad)]
    loop (Branch _ links rechts) pad =
      loop links (pad ++ "0") ++ loop rechts (pad ++ "1")

-- Stap 4: comprimeer de tekst door elke letter te vervangen door zijn bitpatroon
encode :: HuffTree -> String -> String
encode boom tekst =
  let tabel = M.fromList (codes boom)
  in concatMap (\c -> tabel M.! c) tekst

main :: IO ()
main = do
  args <- getArgs
  case args of
    -- drie argumenten: invoer, het gecomprimeerde bestand en het boombestand
    [invoer, gecomprimeerd, boomBestand] -> do
      tekst <- readFile invoer
      let boom = bouwBoom (tel tekst)
          bits = encode boom tekst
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

-- ghc huffmancompress.hs
-- .\huffmancompress.exe text.txt compressed.txt tree.txt