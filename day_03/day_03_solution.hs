import System.Environment
import Data.Maybe (listToMaybe)


-- Day 3 
-- pt 1. - counting axis aligned squares in a binary grid (of trees)
-- pt 2. - also count non axis aligned squares



type Trees =  [(Int,Int)]

to_trees :: String -> Trees
to_trees s = let
    rows = zip [0..] $ lines s -- (y,String)
    result = [read_line i s | (i,s) <- rows]
    in concat $ result
        where 
        read_line :: Int -> String -> [(Int,Int)]
        read_line i line = let cols = zip [0..] line -- (x,String)
            in [(x,i) | (x,cell) <- cols, cell == '#']


-- solution 1
-- starting with top left
get_squares ::  Trees -> (Int,Int) -> Int
get_squares ts (tx,ty) = let 
    top_rights    = filter (\(x,y) -> y==ty && x > tx) ts -- find top-right candidates and extrapolate from there
    squares = map (\(nx,ny) -> let 
        dx = nx - tx
        has_bottom_right = elem (nx,    ny+dx) ts
        has_bottom_left  = elem (nx-dx, ny+dx) ts
        in has_bottom_right && has_bottom_left) top_rights
    in length $ filter id squares



-- solution 2 - non axis aligned squares
-- starting with top left
get_squares_rotated ::  Trees -> (Int,Int) -> Int
get_squares_rotated ts (tx,ty) = let 
    top_rights    = filter (\(x,y) -> y >= ty && x > tx)  ts -- find top-right candidates and extrapolate from there
    squares = map (\(nx,ny) -> let 
        dx = nx - tx
        dy = ny - ty
        has_bottom_right = elem (nx-dy, ny+dx) ts
        has_bottom_left  = elem (tx-dy, ty+dx) ts
        in has_bottom_right && has_bottom_left) top_rights
    in length $ filter id squares




-- (solution 1, solution 2)
run :: String -> IO ()
run s = let trees = to_trees s 
    in
    print (sum $ map (get_squares trees) trees, sum $ map (get_squares_rotated trees) trees)



main :: IO ()
main = getArgs >>= (\args ->
    case listToMaybe args of
        Nothing   -> putStrLn "No puzzle input file"
        Just file -> readFile file >>= run
    )
