import System.Environment
import Data.Maybe (listToMaybe, mapMaybe)
import Data.List (elemIndex)
import Data.List (delete)



type Waypoint = Int
type Distance = Int

color_to_number :: Char -> Maybe Int 
color_to_number x = elemIndex x "roygbv"


calc_distance :: Waypoint -> Waypoint -> Distance 
calc_distance c nxt = case nxt-c of
    x   | x == 0    -> 6 
        | x  < 0    -> x+6
        | otherwise -> x



-- result 1
walk :: [Waypoint] -> Int
walk xs = loop 0 xs 0
    where
        loop :: Waypoint -> [Waypoint] -> Int -> Distance
        loop _ [] accum = accum
        loop current (next:xs) accum = loop next xs (accum + calc_distance current next)



-- getting the best possible next waypoints in order
-- 0 -> 054321
best_next :: Waypoint -> [Waypoint]
best_next x = let (y:xs) = (`mod` 6) <$> (+x) <$> [0..5] 
    in y: (reverse xs) 



-- take our list of best possible next waypoints and try one by one
try_options :: [Waypoint] -> [Waypoint] -> (Waypoint, [Waypoint])
try_options [] _             =  error "I don't think this can happen" 
try_options (x:xs) remaining = case try_get x remaining of
        Just(new_remaining) -> (x, new_remaining)
        Nothing             -> try_options xs remaining 
    where 
    try_get x xs
      | x `elem` xs = Just (delete x xs)
      | otherwise   = Nothing



arrange :: [Waypoint] -> Distance 
arrange xs = loop 0 xs 0
    where
        loop :: Waypoint -> [Waypoint] -> Distance -> Distance 
        loop _ [] accum = accum 
        loop current remaining accum = let 
            (next, new_remaining) = try_options (best_next current) remaining
            dist = calc_distance current next
            in loop next new_remaining (accum + dist)
        
   



run :: String -> IO ()
run x = let nums = mapMaybe color_to_number x in 
        (print . walk ) nums        -- result 1
        >>  (print . arrange) nums  -- result 2


main :: IO ()
main = getArgs >>= (\args ->
    case listToMaybe args of
        Nothing   -> putStrLn "No puzzle input file"
        Just file -> readFile file >>= run
    )
