import qualified Data.Map            as M
import Data.List

main = do
    a <- getLine
    print $ sol2 a

-- Using infinite string
wpf :: String
wpf = concat $ repeat $ "roygbv"

sol1 = solHelper wpf
sol2 = (solHelper2 wpf) . encodeInMap

encodeInMap :: String -> M.Map Char Int
encodeInMap [] = M.empty
encodeInMap (a:as) = M.insertWith (+) a 1 (encodeInMap as)

consume :: Char -> M.Map Char Int -> M.Map Char Int
consume = M.update (\a -> if a == 1 then Nothing else Just (a - 1))
  
solHelper :: String -> String -> Int
solHelper _ [] = 0
solHelper wp (p:ps) = let (nwp, dis) = getNext p (tail wp)
                in dis + solHelper nwp ps

getNext :: Char -> String -> (String, Int)
getNext next (a:as) = if a == next then (a:as, 1) else fmap (+1) $ getNext next as

solHelper2 :: String -> M.Map Char Int -> Int
solHelper2 wp ps = if ps == M.empty
                   then 0
                   else let acs = M.keys ps
                            a@((nwp,len),ch) = head
                                               $ sortBy (\b a -> compare (snd $ fst a) (snd $ fst b))
                                               $ map (\p -> (getNext p (tail wp), p)) acs 
                        in len + solHelper2 nwp (consume ch ps)

