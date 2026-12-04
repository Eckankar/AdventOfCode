import Data.List (transpose)
import Data.List.Split (chunksOf)

minify :: [Char] -> Int
minify ic = findLow 1
    where findLow i =
            if   all (allSame Nothing) $ transpose (chunksOf i ic)
            then i
            else findLow (i+1)

          allSame _ []            = True
          allSame p ('?':cs)      = allSame p cs
          allSame Nothing (c:cs)  = allSame (Just c) cs
          allSame (Just p) (c:cs) = (p == c) && allSame (Just p) cs

main :: IO ()
main = do
    codes <- fmap lines getContents
    print $ sum $ map minify codes
