import Common
import Data.Set (Set)
import Data.Set qualified as Set

main :: IO ()
main = parseAndRun 3 pInput solve1 solve2

pInput = toCoords <$> many (many (oneOf "#.") <* newline)
 where
  toCoords xs = (length xs - 1, Set.fromList [(r, c) | (r, row) <- zip [0 ..] xs, (c, '#') <- zip [0 ..] row])

solve1, solve2 :: (Int, Set (Int, Int)) -> Int
solve1 (m, s) =
  length
    [ ()
    | r0 <- [0 .. m]
    , c0 <- [0 .. m]
    , Set.member (r0, c0) s
    , c1 <- [c0 + 1 .. m]
    , let r1 = r0 + c1 - c0
    , Set.member (r0, c1) s && Set.member (r1, c0) s && Set.member (r1, c1) s
    ]
solve2 (m, s) =
  length
    [ ()
    | r0 <- [0 .. m]
    , c0 <- [0 .. m]
    , Set.member (r0, c0) s
    , r1 <- [r0 .. m]
    , c1 <- [c0 + 1 .. m]
    , let r2 = r0 + c1 - c0
    , let c2 = c0 + r0 - r1
    , let r3 = r1 + c1 - c0
    , let c3 = c1 + r0 - r1
    , Set.member (r1, c1) s && Set.member (r2, c2) s && Set.member (r3, c3) s
    ]
