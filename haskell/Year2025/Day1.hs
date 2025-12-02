import Utils.Run (run, runA)

data Direction = L | R deriving Show
data Rotation = Rotation Direction Int deriving Show

direction :: Char -> Direction
direction 'L' = L
direction 'R' = R

procLine :: String -> Rotation
procLine (c:cs) = Rotation (direction c) (read cs)

procInput :: String -> [Rotation]
procInput = map procLine . lines

rotationMod :: Rotation -> Int
rotationMod (Rotation L x) = -x
rotationMod (Rotation R x) = x

doRotations :: (Int, Int) -> Rotation -> (Int, Int)
doRotations (c, x) r
  | x' == 0 = (c + 1, x')
  | otherwise = (c, x')
  where x' = (x + rotationMod r) `mod` 100

partA :: String -> Int
partA = fst . foldl doRotations (0, 50) . procInput

numZeroCrosses :: Int -> Int -> Int
numZeroCrosses 0 new = abs new `div` 100
numZeroCrosses _ new
  | new <= 0 = abs ((new - 1) `div` 100)
  | otherwise = abs (new `div` 100)

doRotations' :: (Int, Int) -> Rotation -> (Int, Int)
doRotations' (c, x) r = (c + numZeroCrosses x x', x'')
  where x' = x + rotationMod r
        x'' = x' `mod` 100

partB :: String -> Int
partB = fst . foldl doRotations' (0, 50) . procInput

main :: IO ()
main = run partA partB 2025 1
