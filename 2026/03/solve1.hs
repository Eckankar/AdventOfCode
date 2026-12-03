import qualified Data.Map as M

type Point = (Int, Int)

toMap :: [String] -> M.Map Point Char
toMap = M.fromList . concatMap (\(i, r) -> map (\(j, c) -> ((i, j), c)) $ zip [0..] r) . zip [0..]

main :: IO ()
main = do
    input <- fmap (toMap . lines) getContents

    let treeMap = M.filter (== '#') input
    let trees = M.keys treeMap

    let squares = [ [(x0, y0), (x1, y1)]
                  | (x0, y0) <- trees
                  , (x1, y1) <- trees
                  , x0 < x1, y0 < y1
                  , x1 - x0 == y1 - y0
                  , M.member (x0, y1) treeMap
                  , M.member (x1, y0) treeMap
                  ]

    print $ length squares
