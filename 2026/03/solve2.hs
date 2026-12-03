import qualified Data.Map as M

type Point = (Int, Int)

toMap :: [String] -> M.Map Point Char
toMap = M.fromList . concatMap (\(i, r) -> map (\(j, c) -> ((i, j), c)) $ zip [0..] r) . zip [0..]

main :: IO ()
main = do
    input <- fmap (toMap . lines) getContents

    let treeMap = M.filter (== '#') input
    let trees = M.keys treeMap

    let squares = [ [(x0, y0), (x1, y1), (x2, y2), (x3, y3)]
                  | (x0, y0) <- trees
                  , (x1, y1) <- trees
                  , x0 < x1, y0 <= y1
                  , let (x2, y2) = (x1 + (y1-y0), y1 - (x1-x0))
                  , let (x3, y3) = (x2 - (x1-x0), y2 - (y1-y0))
                  , M.member (x2, y2) treeMap
                  , M.member (x3, y3) treeMap
                  ]

    print $ length squares
