
pos 'r' = 0
pos 'o' = 1
pos 'y' = 2
pos 'g' = 3
pos 'b' = 4
pos 'v' = 5

nextPos (d, p) i
    | p == p' = (d + 6,            p')
    | p < p'  = (d + (p' - p),     p')
    | p > p'  = (d + (p' + 6 - p), p')
    where p' = pos i

main :: IO ()
main = do
    is <- getLine

    let (d, _) = foldl nextPos (0, 0) is
    print d
