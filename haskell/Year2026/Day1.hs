import Utils.Run

import Data.List (group, sort)
import Data.List.Extra (sortOn)
import Data.Ord (Down(..))

procInput :: String -> [Int]
procInput = map read . lines

multFirstThree :: [[Int]] -> Int
multFirstThree ((i : _) : (j : _) : (k : _) : _) = i * j * k

partA :: String -> Int
partA = multFirstThree . sortOn (Down . length) . group . sortOn Down . procInput

partB :: String -> Int
partB = multFirstThree . sortOn length . group . sortOn Down . procInput

main :: IO ()
main = run partA partB 2026 1
