module Main where

-- ord zet een Char om naar zijn ASCII-getal, chr doet het omgekeerde
import Data.Char (ord, chr, isAlphaNum, isDigit)

-- ====================================================================
-- Opdracht 1: het datatype Bintree
-- ====================================================================
-- - generiek (werkt met elk type a)
-- - elke node heeft een waarde
-- - geen aparte leafs: een lege tak is gewoon Empty
-- deriving (Show, Read) zorgt dat we de boom kunnen serializeren
data Bintree a = Empty
               | Node (Bintree a) a (Bintree a)
               deriving (Show, Read)

-- ====================================================================
-- Opdracht 2: de functies
-- ====================================================================

-- push: voeg een waarde toe op de juiste plek in de binary search tree
-- kleinere waarden gaan naar links, grotere (of gelijke) naar rechts
push :: (Ord a) => Bintree a -> a -> Bintree a
push Empty x = Node Empty x Empty
push (Node links waarde rechts) x
  | x < waarde = Node (push links x) waarde rechts
  | otherwise  = Node links waarde (push rechts x)

-- pushlist: push een hele lijst, één element per keer, op de boom
pushlist :: (Ord a) => Bintree a -> [a] -> Bintree a
pushlist boom xs = foldl push boom xs

-- maptree: pas een functie toe op elke waarde in de boom
maptree :: (a -> b) -> Bintree a -> Bintree b
maptree _ Empty = Empty
maptree f (Node links waarde rechts) =
  Node (maptree f links) (f waarde) (maptree f rechts)

-- filtertree: geef (in-order) alle waarden terug die aan de voorwaarde voldoen
filtertree :: (a -> Bool) -> Bintree a -> [a]
filtertree _ Empty = []
filtertree p (Node links waarde rechts) =
  filtertree p links ++ [waarde | p waarde] ++ filtertree p rechts

-- preorder: eerst de waarde, dan links, dan rechts
preorder :: Bintree a -> [a]
preorder Empty = []
preorder (Node links waarde rechts) =
  [waarde] ++ preorder links ++ preorder rechts

-- postorder: eerst links, dan rechts, dan de waarde
postorder :: Bintree a -> [a]
postorder Empty = []
postorder (Node links waarde rechts) =
  postorder links ++ postorder rechts ++ [waarde]

-- inorder: eerst links, dan de waarde, dan rechts (geeft gesorteerde volgorde)
inorder :: Bintree a -> [a]
inorder Empty = []
inorder (Node links waarde rechts) =
  inorder links ++ [waarde] ++ inorder rechts

-- ====================================================================
-- Opdracht 3: serializatie (de boom wegschrijven en teruglezen)
-- ====================================================================
main :: IO ()
main = do
  -- 1. lees de namen en leeftijden uit het bestand in één String
  inhoud <- readFile "gegevens.txt"

  -- 2. plaats m.b.v. pushlist alle letters en cijfers in een binary tree
  --    (spaties en regeleindes laten we weg met filter isAlphaNum)
  let tekens = filter isAlphaNum inhoud
      boom   = pushlist Empty tekens

  -- 3. zet m.b.v. maptree alle tekens om naar Int (de ASCII-waarde)
  let boomInt = maptree ord boom

  -- 4. schrijf de boom weg naar tree.txt (show maakt er een String van)
  writeFile "tree.txt" (show boomInt)

  -- 5. lees tree.txt weer in en zet m.b.v. read om naar een boom
  tekst <- readFile "tree.txt"
  let teruggelezen = read tekst :: Bintree Int

  -- 6. zet m.b.v. maptree alle Ints weer terug naar Char
  let boomChar = maptree chr teruggelezen

  -- 7. maak met een in-order traversal een String van de boom
  -- 8. en druk deze af op het scherm
  putStrLn "in-order traversal:"
  putStrLn (inorder boomChar)

  -- 9. haal met filtertree uitsluitend de cijfers uit de boom
  -- 10. en druk deze af op het scherm
  putStrLn "alleen de cijfers:"
  putStrLn (filtertree isDigit boomChar)
