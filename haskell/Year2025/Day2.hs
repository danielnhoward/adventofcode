import Utils.Run
import Data.List.Extra (splitOn)

getRange :: String -> (Int, Int)
getRange = getRange' ""
  where getRange' :: String -> String -> (Int, Int)
        getRange' cur ('-':cs) = (read (reverse cur), read cs)
        getRange' cur (c:cs) = getRange' (c:cur) cs
        getRange' cur _ = error ("bad range: " ++ cur)

procInput :: String -> [(Int, Int)]
procInput = map getRange . splitOn ","

getRangeInts :: (Int, Int) -> [Int]
getRangeInts (x, y) = [x..y]

isInvalid :: Int -> Bool
isInvalid x = even s && x1 == x2
  where x' = show x
        s = length x'
        (x1, x2) = splitAt (s `div` 2) x'

partA :: String -> Int
partA = sum . concatMap (filter isInvalid . getRangeInts) . procInput

splitEqual :: String -> Int -> [String]
splitEqual "" _ = []
splitEqual cs x = s:splitEqual s' x
  where (s, s') = splitAt x cs

isInvalid' :: String -> Bool
isInvalid' cs = invalidLength s
  where s = length cs
        invalidLength :: Int -> Bool
        invalidLength 0 = False
        invalidLength x
          | s `mod` x == 0 = (all (c' ==) cs' && not (null cs')) || invalidLength (x - 1)
          | otherwise = invalidLength (x - 1)
          where (c':cs') = splitEqual cs x

partB :: String -> Int
partB = sum . concatMap (filter (isInvalid' . show) . getRangeInts) . procInput

main :: IO ()
main = run partA partB 2025 2
