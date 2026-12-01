import System.IO (readFile')
import qualified Data.HashMap.Strict as HM
import Data.Hashable (Hashable)
import Data.List (sortOn)
import Data.Ord (Down(..))
import Text.Printf (printf)

readPuzzleInputToInt :: String -> IO [Int]

readPuzzleInputToInt fileLocation = do 
    contents <- readFile' fileLocation
    return (map (read :: String -> Int) (lines contents)) -- lines splits into array on \n character



solveOne :: [Int] -> IO Int  

solveOne input = do 
    -- let inputSum = map (\x -> (x, 1))
    let collection = HM.fromListWith (+) [(x, 1 :: Int ) | x <- input]

    -- collect the 3 largest values 
    let orderedCollection =  sortOn (Down . snd) (HM.toList collection)

    return ( fst (orderedCollection !! 0 ) * fst (orderedCollection !! 1 ) * fst (orderedCollection !! 2 ) ) 

solveTwo :: [Int] -> IO Int  

solveTwo input = do 
    -- let inputSum = map (\x -> (x, 1))
    let collection = HM.fromListWith (+) [(x, 1 :: Int ) | x <- input]

    -- collect the 3 largest values 
    let orderedCollection =  sortOn snd (HM.toList collection)

    return ( fst (orderedCollection !! 0 ) * fst (orderedCollection !! 1 ) * fst (orderedCollection !! 2 ) ) 


main :: IO ()
main = do 
    puzzleInput <- readPuzzleInputToInt "day01/puzzleInput.txt" 
    solutionOne <- solveOne puzzleInput
    solutionTwo <- solveTwo puzzleInput
    printf "Part One: %d, Part Two: %d\n" solutionOne solutionTwo
