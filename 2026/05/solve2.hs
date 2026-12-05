import qualified Data.Set as S

import Control.Applicative ((<$>), Applicative(..), Alternative((<|>)))
import Control.Lens.Combinators
import Control.Lens.Operators
import Data.Char (isDigit)
import Data.Maybe (fromJust)
import Numeric.Lens
import Text.ParserCombinators.ReadP
import Debug.Trace (traceShow)

data Button
    = BApp Char
    | BMul Int
    | BDiv Int
    | BRep Char Char
    | BOct
    | BBksp
    deriving (Show, Eq)

parseInt :: ReadP Int
parseInt = do
    sign <- option '0' (char '-')
    digits <- munch1 isDigit
    return $ read $ sign : digits

parseButton :: ReadP Button
parseButton = between (char '[') (char ']') parseButton'
    where parseButton' =
                (BApp <$> satisfy isDigit)
            <|> (BMul <$> (char '*' *> parseInt))
            <|> (BDiv <$> (char '/' *> parseInt))
            <|> (do from <- satisfy isDigit
                    string "->"
                    to <- satisfy isDigit
                    return $ BRep from to)
            <|> (return BOct <* string "oct")
            <|> (return BBksp <* string "bksp")


runParser p = fst . head . filter (null . snd) . readP_to_S p

pressButton d (BApp c)   = read (show d ++ [c])
pressButton d (BMul i)   = d * i
pressButton d (BDiv i)   = d `div` i
pressButton d (BRep f t) = read $ map rep $ show d
    where rep c = if f == c then t else c
pressButton d BOct       = read (d ^. re octal)
pressButton d BBksp      = read $ ('0':) $ init $ show d

pressButtonMax m d b = if r > m then d else r
    where r = pressButton d b

reachable :: [Button] -> S.Set Int
reachable btns = reachable' (S.singleton 0) S.empty
    where reachable' s seen = if S.null sNew then seen' else reachable' sNew seen'
            where sNew  = S.difference s' seen'
                  s'    = S.unions $ S.map (\d -> S.fromList $ map (pressButtonMax 9999 d) btns) s
                  seen' = S.union s seen

main :: IO ()
main = do
    buttons <- fmap (map (runParser parseButton) . words) getLine
    print $ sum $ reachable buttons
