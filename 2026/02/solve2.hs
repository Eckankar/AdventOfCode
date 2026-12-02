import Data.List (sortOn)

pos 'r' = 0
pos 'o' = 1
pos 'y' = 2
pos 'g' = 3
pos 'b' = 4
pos 'v' = 5

pos2 'r' = -6
pos2 i   = - pos i

nextPos (d, p) i
    | p == p' = (d + 6,            p')
    | p < p'  = (d + (p' - p),     p')
    | p > p'  = (d + (p' + 6 - p), p')
    where p' = pos i

main :: IO ()
main = do
    is <- getLine

    let (d, _) = foldl nextPos (0, 0) $ sortOn pos2 is
    print d
