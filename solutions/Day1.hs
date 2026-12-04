import Common
import Data.Map qualified as Map

main :: IO ()
main = parseAndRun 1 pLines solve1 solve2

pLines :: Parser [Int]
pLines = many (pInt <* optional newline)

solve1, solve2 :: [Int] -> Int
solve1 = solveBoth Down
solve2 = solveBoth id

solveBoth down = product . map fst . take 3 . sortOn (down . snd) . Map.assocs . Map.fromListWith (+) . map (,1 :: Int)