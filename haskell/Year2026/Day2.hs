import Utils.Run

import Data.List (singleton, sortOn, elemIndex)
import Data.Function (on)
import Data.Char (toUpper)

data Waypoint = R | O | Y | G | B | V deriving (Show, Read, Enum, Eq)

procInput :: String -> [Waypoint]
procInput = map (read . singleton . toUpper)

getValues :: [Waypoint] -> [Int]
getValues = map fromEnum

(|-|) :: Waypoint -> Waypoint -> Int
w |-| w'
  | w == w'   = 6
  | otherwise = ((-) `on` fromEnum) w w' `mod` 6

pairs :: [a] -> [(a, a)]
pairs xs = zip xs (tail xs)

distance :: [Waypoint] -> Int
distance = foldl (\acc -> (acc +) . uncurry (flip (|-|))) 0 . pairs . (R :)

partA :: String -> Int
partA = distance . procInput

order :: [Waypoint]
order = [R, V, B, G, Y, O]

partB :: String -> Int
partB = distance . sortOn (`elemIndex` order) . procInput

main :: IO ()
main = run partA partB 2026 2
