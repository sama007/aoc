import qualified Data.Map as M

data Cmd = R | O | Y | G | V | B
  deriving (Eq, Ord, Enum, Bounded, Read)

instance Show Cmd where
  show R = "r"
  show O = "o"
  show Y = "y"
  show G = "g"
  show V = "v"
  show B = "b"


parseCmd :: Char -> Cmd
parseCmd 'r' = R
parseCmd 'o' = O
parseCmd 'y' = Y
parseCmd 'g' = G
parseCmd 'v' = V
parseCmd 'b' = B



moveCnt :: M.Map Cmd Int -> Cmd -> Cmd -> Int
moveCnt m pos cmd = moveCntByIdx i j where
  i = m M.! pos
  j = m M.! cmd
  moveCntByIdx i j
    | i == j = 6
    | i > j = 6 - i + j
    | i < j = j-i
  

  

calcDist :: [Cmd] -> Int
calcDist program = foldl (\cnt (pos,cmd) -> cnt + moveCnt posMap pos cmd) (moveCnt posMap R (head program)) zippedList where
  zippedList = zip program (drop 1 program)
  posMap = M.fromList [(R, 0), (O, 1), (Y, 2), (G, 3), (B, 4), (V, 5)]
  
main :: IO ()
main = readFile "d2_2.in" >>= \content ->
  let program = map parseCmd content
  in print (calcDist program)
