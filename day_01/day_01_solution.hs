import System.Environment
import Data.Maybe (listToMaybe)
import qualified Data.Map.Strict as Map
import Data.List (sortOn)
import Data.Ord (Down(..))



-- giving a list of ints, take the three with the most and the tree with the least occurances and for both sets multiply the three numbers
type Counter = Map.Map Int Int


count_occurances :: [Int] -> Counter
count_occurances xs = loop xs Map.empty
    where
        loop :: [Int] -> Counter -> Counter
        loop [] accum     = accum
        loop (x:xs) accum = let new_accum = Map.insertWith (+) x 1 accum in loop xs new_accum 

mul_top_three :: Counter -> Int
mul_top_three m = x*y*z where (x:y:z:_) = (map fst . sortOn (Down . snd) . Map.toList) m

mul_bottom_three :: Counter -> Int
mul_bottom_three m = x*y*z where (x:y:z:_) = (map fst . sortOn snd . Map.toList) m




-- prints (result 1, result 2)
run :: String -> IO ()
run = print . ((,) <$> mul_bottom_three <*> mul_top_three) . count_occurances . map (\s -> read s :: Int) . lines 

main :: IO ()
main = getArgs >>= (\args ->
    case listToMaybe args of
        Nothing   -> putStrLn "No puzzle input file"
        Just file -> readFile file >>= run
    )
