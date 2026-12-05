import Common
import Data.Char
import Data.Containers.ListUtils
import Data.Set qualified as Set
import Numeric

main :: IO ()
main = parseAndRun 5 (pButton `sepBy` space) solve1 solve2

pButton =
  choice . map (try . between (char '[') (char ']')) $
    [ append <$> digit
    , mult <$> (char '*' *> digit)
    , divide <$> (char '/' *> digit)
    , replace <$> digit <*> (string "->" *> digit)
    , octal <$ string "oct"
    , bksp <$ string "bksp"
    ]

append c "0" = [c]
append c s = s ++ [c]
mult c s = show $ read s * digitToInt c
divide c s = show $ read s `div` digitToInt c
replace c1 c2 s = map (\x -> if x == c1 then c2 else x) s
octal s = showOct (read s :: Int) ""
bksp [_] = "0"
bksp s = init s

solve1, solve2 :: [String -> String] -> Int
solve1 = sum . nubOrd . map (read . foldl (flip id) "0") . replicateM 3
solve2 buttons = sum . map read . Set.toList $ untilSame step (Set.singleton "0")
  where
  step seen = Set.unions (seen : map (Set.filter ((<= 4) . length) . flip Set.map seen) buttons)