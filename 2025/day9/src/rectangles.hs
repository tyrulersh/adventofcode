import Data.List (tails)
import Data.List.Split (splitOn)
import Debug.Trace

main :: IO ()
main = interact (selector . lines)
  where selector ("part1":coordinateStrings) = show $ part1 $ map readCoordinate coordinateStrings
        selector ("part2":coordinateStrings) = show $ part2 $ map readCoordinate coordinateStrings

readCoordinate :: String -> (Int,Int)
readCoordinate = toTuple . map read . splitOn ","
  where toTuple [x,y] = (x,y)

part1 :: [(Int,Int)] -> Int
part1 coordinates = maximum $ map maximum $ filter ((/=) []) $ zipWith allAreas coordinates (tail $ tails coordinates)
  where allAreas c cs = map (area c) cs

area :: (Int,Int) -> (Int,Int) -> Int
area (x,y) (x',y') = (magnitude x x') * (magnitude y y')
  where magnitude a b = 1 + (abs (a - b))

part2 :: [(Int,Int)] -> Int
part2 _ = 55555
