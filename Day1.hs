import System.IO ( hGetContents, withFile, IOMode(ReadMode) ) 
import Data.Map as Map ( empty, insert, lookup, toList, Map )
import Data.List (sortBy)
import Data.Ord (Down (..), comparing)

addLineToTally :: String -> Map String Int -> Map String Int
addLineToTally num tally = case lookedUpVal of
    Nothing -> Map.insert num 1 tally
    Just numCount -> Map.insert num (numCount + 1) tally
    where
        lookedUpVal  = Map.lookup num tally


take3Most :: [(String, b)] -> Int
take3Most xs = Prelude.foldr (*) 1 $ (Prelude.map (read @Int)) . fst . unzip $ Prelude.take 3 xs

main :: IO ()
main = withFile "Day1input.txt" ReadMode $ \handle -> do
    contents <- hGetContents handle
    let contentLines = lines contents
    let tally :: Map String Int = Prelude.foldr addLineToTally Map.empty contentLines
    let topToDownMost = sortBy (comparing (Down . snd)) (Map.toList tally)
    let top3Mult = take3Most topToDownMost
    putStrLn $ "第一部分的解为"
    putStrLn . show $ top3Mult
    let bottom3Mult = take3Most . reverse $ topToDownMost
    putStrLn $ "第二部分的解为"
    putStrLn . show $ bottom3Mult
