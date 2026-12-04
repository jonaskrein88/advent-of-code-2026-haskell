import System.Environment
import Data.Maybe (listToMaybe)
import Data.List (transpose)
import Data.List (nub)

-- Day 3 
-- pt 1. - getting the shortest pattern that when repeated yields the result; accumulate for each line
-- pt 2. - treat lines as one string by removing linebreaks and evaluate


slice :: Int -> String -> [String]
slice _ [] = []
slice n s = take n s : slice n (drop n s)


test :: [String] -> Bool
test xs = let
    m = transpose xs
    matches = map ( (<= 1) . length . nub . remove_wildcards) m -- checking for length <= 1 because a substring of ?s would be reduced to empty
    in and matches
    where
        remove_wildcards = filter (/= '?')


find_solution :: String -> Int
find_solution s = loop s 1
    where 
        loop :: String -> Int -> Int
        loop s i = if (test $ slice i s) 
            then i 
            else loop s (i+1)


-- (solution 1, solution 2)
run :: String -> IO ()
run s = (print . sum . map find_solution . lines) s
    >> (print . find_solution . (filter (/= '\n'))) s


main :: IO ()
main = getArgs >>= (\args ->
    case listToMaybe args of
        Nothing   -> putStrLn "No puzzle input file"
        Just file -> readFile file >>= run
    )
