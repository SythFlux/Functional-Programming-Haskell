module Huffman where

-- sort/group om letters te tellen, sortBy om op aantal te sorteren
import Data.List (sort, group, sortBy)
import Data.Ord (comparing)
-- We gebruiken een Map (uit containers) als snelle code-tabel.
-- De opdracht noemt Data.HashMap.Lazy, maar Data.Map is standaard
-- aanwezig en houdt het simpel (geen extra library nodig).
import qualified Data.Map as M

-- De Huffman-boom (oftewel de coderingsboom):
-- - een Leaf bevat een gewicht (hoe vaak een letter voorkomt) en de letter
-- - een Branch bevat het opgetelde gewicht en twee deelbomen
-- deriving (Show, Read) zodat we de boom kunnen serializeren naar een bestand
data HuffTree = Leaf Int Char
              | Branch Int HuffTree HuffTree
              deriving (Show, Read)

-- het gewicht (aantal voorkomens) van een boom opvragen
gewicht :: HuffTree -> Int
gewicht (Leaf w _)     = w
gewicht (Branch w _ _) = w

-- Stap 1: tel hoe vaak elke letter voorkomt.
-- sort zet gelijke letters naast elkaar, group maakt er groepjes van,
-- en per groepje onthouden we de letter en hoe groot het groepje is.
tel :: String -> [(Char, Int)]
tel tekst = map (\g -> (head g, length g)) (group (sort tekst))

-- Stap 2: bouw de coderingsboom.
-- Maak van elke letter een Leaf en voeg daarna telkens de twee
-- bomen met het kleinste gewicht samen, tot er één boom over is.
bouwBoom :: [(Char, Int)] -> HuffTree
bouwBoom telling = combineer (map maakBlad telling)
  where
    maakBlad (c, n) = Leaf n c
    combineer [boom] = boom
    combineer bomen =
      -- sorteer op gewicht en pak de twee lichtste bomen
      let (a:b:rest) = sortBy (comparing gewicht) bomen
          samen      = Branch (gewicht a + gewicht b) a b
      in combineer (samen : rest)

-- Stap 3: stel de codetabel op (letter -> bitpatroon).
-- We lopen de boom af: naar links voegt een '0' toe, naar rechts een '1'.
codes :: HuffTree -> [(Char, String)]
-- speciaal geval: bestaat de tekst uit maar één soort letter,
-- dan is de boom één blad en geven we die letter de code "0"
codes (Leaf _ c) = [(c, "0")]
codes boom = loop boom ""
  where
    loop (Leaf _ c) pad             = [(c, pad)]
    loop (Branch _ links rechts) pad =
      loop links (pad ++ "0") ++ loop rechts (pad ++ "1")

-- Stap 4: comprimeer de tekst.
-- Vervang elke letter door zijn bitpatroon uit de tabel.
encode :: HuffTree -> String -> String
encode boom tekst =
  let tabel = M.fromList (codes boom)
  in concatMap (\c -> tabel M.! c) tekst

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
