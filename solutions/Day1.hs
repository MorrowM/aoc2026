import Common
import Data.List.NonEmpty qualified as NE
import Data.Ord

main :: IO ()
main = parseAndRun 1 pLines solve1 solve2

pLines :: Parser [Int]
pLines = many (pInt <* optional newline)

solve1, solve2 :: [Int] -> Int
solve1 = solveBoth Down
solve2 = solveBoth id

solveBoth down = product . map NE.head . take 3 . sortOn (down . length) . NE.group . sort
