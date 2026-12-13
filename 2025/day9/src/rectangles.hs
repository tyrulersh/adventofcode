import Data.List (tails)
import Data.List.Split (splitOn)
import Debug.Trace

main :: IO ()
main = interact (selector . lines)
  where selector ("part1":coordinateStrings) = show $ part1 $ map readPoint coordinateStrings
        selector ("part2":coordinateStrings) = show $ orientation $ map readPoint coordinateStrings

type Point = (Int,Int)
type Segment = (Point, Point)
data Orientation =  Clockwise | CounterClockwise deriving (Show, Eq)
data Direction = North | East | South | West deriving (Show, Eq)

readPoint :: String -> Point
readPoint = toTuple . map read . splitOn ","
  where toTuple [x,y] = (x,y)

part1 :: [Point] -> Int
part1 points = maximum $ map maximum $ filter ((/=) []) $ zipWith allAreas points (tail $ tails points)
  where allAreas c cs = map (area c) cs

area :: Point -> Point -> Int
area (x,y) (x',y') = (magnitude x x') * (magnitude y y')
  where magnitude a b = 1 + (abs (a - b))

part2 :: [Point] -> Int
part2 points = length $ toSegments points
  where segments = toSegments points

-- a list of segments from the given list of points that are assumed to wrap with no diagonals
toSegments :: [Point] -> [Segment]
toSegments ps = zip ps $ tail $ cycle ps

-- determines clockwise orientation of the set of points
orientation :: [Point] -> Orientation
orientation ps = if totalRotation > 0 then Clockwise else CounterClockwise
  where segments = toSegments ps
        pairs = traceShowId $ zip segments $ tail $ cycle segments
        rotations = traceShowId $ map (uncurry degreeRotation) pairs
        totalRotation = sum rotations

degreeRotation :: Segment -> Segment -> Int
degreeRotation (p,q) (p',q') = rotation' (direction (q `minus` p)) (direction (q' `minus` p'))
  where minus (x,y) (x',y') = (x-x',y-y')
        rotation' North North = 0
        rotation' East East = 0
        rotation' South South = 0
        rotation' West West = 0
        rotation' North East = 90
        rotation' North West = -90
        rotation' South East = -90
        rotation' South West = 90
        rotation' East North = -90
        rotation' East South = 90
        rotation' West North = 90
        rotation' West South = -90

-- assumes point is vector parallel to x or y axis, thus
-- one of the x or y must be zero
direction :: Point -> Direction
direction (x, y)
  | y < 0 = North
  | y > 0 = South
  | x < 0 = West
  | x > 0 = East
