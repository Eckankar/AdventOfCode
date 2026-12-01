import qualified Data.Map.Lazy as M
import Data.List (sortOn)
import Debug.Trace (traceShowId)

inc Nothing  = Just 1
inc (Just i) = Just (i+1)

main :: IO ()
main = do
    ids <- fmap (map (read :: String -> Int) . lines) getContents
    let m = foldl (\m i -> M.alter inc i m) M.empty ids
    let ml = foldl (*) 1 $ map fst $ take 3 $ sortOn (\i -> - snd i) $ M.toList m
    print ml
