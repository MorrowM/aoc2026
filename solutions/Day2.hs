import Common

main :: IO ()
main = parseAndRun 2 pInput solve1 solve2

colors = "roygbv"

pInput :: Parser [Int]
pInput = many $ do
  c <- oneOf colors
  Just x <- pure $ elemIndex c colors
  return x

dist x y
  | x < y = y - x
  | otherwise = length colors + y - x

solve1, solve2 :: [Int] -> Int
solve1 = sum . (zipWith dist <*> tail) . (0 :)
solve2 = solve1 . sortOn (negate . (`mod` length colors) . pred)