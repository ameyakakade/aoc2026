import qualified Data.Map            as M
import Data.List

main = interact $ show . p2 . map read . lines

p1 = fn (\a b -> compare b a)
p2 = fn compare

fn :: (Int -> Int -> Ordering) -> [Int] -> Int
fn cmp = foldl' (*) 1 . map fst . take 3 . sortBy (\(_,a) (_,b) -> cmp a b) . freq

freq :: [Int] -> [(Int,Int)]
freq =  M.toList . foldl' (\acc v -> M.insertWith (+) v 1 acc) M.empty

-- Alternate solution without map
fn' :: (Int -> Int -> Ordering) -> [Int] -> Int
fn' cmp = foldl' (*) 1 . map fst . take 3 . sortBy (\(_,a) (_,b) -> cmp a b) . encode . sort

encode ls = foldl' (\acc@((elem, freq):as) v -> if elem == v then (elem, freq+1):as else (v, 1):acc)
            [(head ls, 1)] (tail ls)
