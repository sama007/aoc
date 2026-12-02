import qualified Data.Map.Lazy as Map
import qualified Data.List as L


samadd a b = a + b

formMapFromList :: [Int] -> Map.Map Int Int
formMapFromList  = L.foldl' (\m i -> Map.insertWith (+) i 1 m) Map.empty

sortByValues m = (L.sortBy (\(k1,v1) (k2,v2) -> compare v1 v2) (Map.toAscList m))


mltplyTop3 :: [(Int, Int)] -> (Int,Int)
mltplyTop3 a = foldl (\(i,_) (j,_) -> (i*j, 1)) (1,1) (take 3 (reverse a))

mltplyBottom3 :: [(Int, Int)] -> (Int,Int)
mltplyBottom3 a = foldl (\(i,_) (j,_) -> (i*j, 1)) (1,1) (take 3 a)


main :: IO ()
main = readFile "d1.in" >>= \contents ->
  let inputLinesStr = lines contents
      inputLines = map read inputLinesStr :: [Int]
  in print (mltplyBottom3 (sortByValues (formMapFromList inputLines)))
  
  
