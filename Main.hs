import System.IO (readFile')
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Control.Monad (forM, forM_)
import Text.Printf (printf)

readPuzzleInputToInt :: String -> IO [Int]

readPuzzleInputToInt fileLocation = do 
    contents <- readFile' fileLocation
    return (map (read :: String -> Int) (lines contents)) -- lines splits into array on \n character

readPuzzleInputByChar :: String -> IO [Char]

readPuzzleInputByChar fileLocation = do 
    contents <- readFile' fileLocation 
    return (head (lines contents))

way_point_idx :: HashMap Char Int 
way_point_idx = HM.fromList 
    [('r', 1),
    ('o', 2),
    ('y', 3),
    ('g', 4),
    ('b', 5),
    ('v', 6)]

findCost :: [Char] -> IO Int
findCost program = do
    costs <- forM (zip [0..] program) $ \(idx, x) -> do

        let prev_program_idx = idx - 1

        let current_point = if prev_program_idx < 0 then 'r' 
                            else program !! prev_program_idx 

        let curr_idx_maybe = HM.lookup current_point way_point_idx
        let curr_idx = case curr_idx_maybe of -- TODO: wrap this into a utility function
                Just n -> n
                Nothing -> 0

        let next_point_maybe = HM.lookup x way_point_idx 
        let next_point = case next_point_maybe of -- TODO: wrap this into a utility function
                Just n -> n
                Nothing -> 0

        let cost = if (curr_idx == next_point) then 6 :: Int 
                   else if next_point < curr_idx then (6 - (curr_idx - next_point)) :: Int
                   else (next_point - curr_idx ) :: Int

        return cost

    let totalCost = sum costs
    return totalCost


findMaximalProgram :: [Char] -> [Char]
findMaximalProgram program = do 

    let collection = HM.fromListWith (+) [(x, 1 :: Int ) | x <- program] -- TODO: put into utils
    -- print collection 
    let repeat_r = case (HM.lookup 'r' collection) of 
            Just n -> n 
            Nothing -> 0
    let repeat_o = case (HM.lookup 'o' collection) of 
            Just n -> n 
            Nothing -> 0

    let repeat_y = case (HM.lookup 'y' collection) of 
            Just n -> n 
            Nothing -> 0

    let repeat_g = case (HM.lookup 'g' collection) of 
            Just n -> n 
            Nothing -> 0
    let repeat_b = case (HM.lookup 'b' collection) of 
            Just n -> n 
            Nothing -> 0
    let repeat_v = case (HM.lookup 'v' collection) of 
            Just n -> n 
            Nothing -> 0

    replicate repeat_r 'r' ++ replicate repeat_v 'v' ++ replicate repeat_b 'b' ++ replicate repeat_g 'g' ++ replicate repeat_y 'y' ++ replicate repeat_o 'o'

main :: IO ()
main = do 
    puzzleInput <- readPuzzleInputByChar "day02/puzzleInput.txt" 
    cost <- findCost puzzleInput

    let maxProgram = findMaximalProgram puzzleInput
    costTwo <- findCost maxProgram

    printf "Part One: %d, Part Two: %d\n" cost costTwo
