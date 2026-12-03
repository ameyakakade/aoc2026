-- Part 1
import           Data.List
import qualified Data.Set  as S

main = interact $ show . p2 . lines

p1 = sol . inp

inp :: [String] -> S.Set (Int, Int)
inp s = fst $ foldl' (\(s, i) x -> (s `S.union` S.cartesianProduct (S.singleton i) (helper x), i+1)) (S.empty, 0) s
  where helper x = fst $ foldl' (\(s, i) c -> if c == '#' then (S.insert i s, i+1) else (s, i+1) ) (S.empty, 0) x

sol :: S.Set (Int, Int) -> Int
sol inp = S.size $ S.foldl' (\acc e -> S.union (find_square e inp) acc) S.empty inp

find_square st@(sx,sy) s =
    let a = (\(x,y) -> S.filter (\(xa,ya) -> xa == x && ya > y || ya == y && xa > x) s) st
        b = S.filter (\(x,y) -> x /= sx && y /= sy ) $ S.cartesianProduct (S.map fst a) (S.map snd a)
    in S.map (\(x,y) -> (x,y,sx,sy))
       $ S.filter (\(x,y) -> abs (sx-x) == abs (sy-y))
       $ S.intersection b s
