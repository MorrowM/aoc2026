import Common
import Data.Array
import Data.Array.IArray qualified as A

main :: IO ()
main = parseAndRun 3 pInput solve1 solve2

pInput = toArr <$> many (many (True <$ char '#' <|> False <$ char '.') <* newline)
 where
  toArr xs = array ((0, 0), (length xs - 1, length (head xs) - 1)) [((r, c), occupied) | (r, row) <- zip [0 ..] xs, (c, occupied) <- zip [0 ..] row]

solve1, solve2 :: Array (Int, Int) Bool -> Int
solve1 arr =
  length
    [ ()
    | r <- [0 .. maxRow]
    , c <- [0 .. maxCol]
    , exists (r, c)
    , c' <- [c + 1 .. maxCol]
    , let r' = r + c' - c
    , exists (r, c') && exists (r', c) && exists (r', c')
    ]
 where
  (maxRow, maxCol) = snd (bounds arr)
  exists coord = fromMaybe False $ arr A.!? coord
solve2 arr =
  length
    [ ()
    | r0 <- [0 .. maxRow]
    , c0 <- [0 .. maxCol]
    , exists (r0, c0)
    , r1 <- [r0 .. maxRow]
    , c1 <- [c0 + 1 .. maxCol]
    , let r2 = r0 + c1 - c0
    , let c2 = c0 + r0 - r1
    , let r3 = r1 + c1 - c0
    , let c3 = c1 + r0 - r1
    , exists (r1, c1) && exists (r2, c2) && exists (r3, c3)
    ]
 where
  (maxRow, maxCol) = snd (bounds arr)
  exists coord = fromMaybe False $ arr A.!? coord
