import Common
import Data.IntMap qualified as Map

main :: IO ()
main = parseAndRun 4 pInput solve1 solve2

pInput = many (many1 (oneOf "roygbv?") <* newline)

univalent :: (Eq a) => [(Int, a)] -> Bool
univalent xs = foldr (\kv acc -> maybe False acc . insertNoUpdate kv) (const True) xs Map.empty
 where
  insertNoUpdate (k, Just -> v) = Map.alterF ((v <$) . guard . (`elem` [Nothing, v])) k

hasPatternOfLen :: Int -> String -> Bool
hasPatternOfLen n = univalent . filter ((/= '?') . snd) . zip (cycle [1 .. n])

minPatternLen :: String -> Int
minPatternLen s = head $ filter (`hasPatternOfLen` s) [1 ..]

solve1, solve2 :: [String] -> Int
solve1 = sum . map minPatternLen
solve2 = minPatternLen . concat
