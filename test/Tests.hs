module Main where

import Test.HUnit
import Control.Parallel.Strategies
import Control.DeepSeq
import Data.List (sort)

oddEvenMerge :: Ord a => [a] -> [a] -> [a]
oddEvenMerge [] ys = ys
oddEvenMerge xs [] = xs
oddEvenMerge [x] [y] = [min x y, max x y]
oddEvenMerge xs ys =
    let n = length xs
        m = length ys
     
        odds_x = [xs !! i | i <- [0, 2..n-1], i < n]
        evens_x = [xs !! i | i <- [1, 3..n-1], i < n]
        odds_y = [ys !! i | i <- [0, 2..m-1], i < m]
        evens_y = [ys !! i | i <- [1, 3..m-1], i < m]
        
        merged_odds = oddEvenMerge odds_x odds_y
        merged_evens = oddEvenMerge evens_x evens_y
        
        interleaved = interleaveLists merged_odds merged_evens
        
     
    in compareExchangeFinal interleaved

interleaveLists :: [a] -> [a] -> [a]
interleaveLists [] ys = ys
interleaveLists xs [] = xs
interleaveLists (x:xs) (y:ys) = x : y : interleaveLists xs ys

compareExchangeFinal :: Ord a => [a] -> [a]
compareExchangeFinal [] = []
compareExchangeFinal [x] = [x]
compareExchangeFinal xs =
    let len = length xs
     
        pass1 = compareExchangePairs xs 0 len
        pass2 = compareExchangePairs pass1 1 len
    in if len <= 2 then pass1 else iterateCompareExchange pass2 len 0

iterateCompareExchange :: Ord a => [a] -> Int -> Int -> [a]
iterateCompareExchange xs len passes
    | len <= 2 = xs
    | passes >= len = xs  
    | otherwise =
        let passEven = compareExchangePairs xs 0 len
            passOdd = compareExchangePairs passEven 1 len
        in if passOdd == xs
           then xs  
           else iterateCompareExchange passOdd len (passes + 1)

compareExchangePairs :: Ord a => [a] -> Int -> Int -> [a]
compareExchangePairs xs offset len
    | offset >= len - 1 = xs
    | otherwise =
        let indices = [i | i <- [offset, offset+2..len-2], i+1 < len]
            result = foldl compareExchangePair xs indices
        in result

compareExchangePair :: Ord a => [a] -> Int -> [a]
compareExchangePair xs i
    | i + 1 >= length xs = xs
    | otherwise =
        let a = xs !! i
            b = xs !! (i + 1)
        in if a <= b
           then xs
           else swapElements xs i (i + 1)

swapElements :: [a] -> Int -> Int -> [a]
swapElements xs i j
    | i >= length xs || j >= length xs || i >= j = xs
    | otherwise =
        let (before, rest) = splitAt i xs
            (atI, middle) = splitAt 1 rest
            (between, rest2) = splitAt (j - i - 1) middle
            (atJ, after) = splitAt 1 rest2
        in before ++ atJ ++ between ++ atI ++ after

batcherSort :: (Ord a, NFData a) => Strategy [a] -> [a] -> [a]
batcherSort strat xs
    | length xs <= 1 = xs
    | otherwise =
        let n = length xs
            (left, right) = splitAt (n `div` 2) xs
            sortedLeft = batcherSort strat left `using` strat
            sortedRight = batcherSort strat right `using` strat
        in oddEvenMerge sortedLeft sortedRight

parallelStrategy :: (NFData a) => Int -> Strategy [a]
parallelStrategy k = parBuffer k rdeepseq

-- Test 1: Empty list
testEmptyList :: Test
testEmptyList = TestCase $ do
    let input = [] :: [Int]
    let result = batcherSort (parallelStrategy 2) input
    assertEqual "Empty list should remain empty" [] result

-- Test 2: Single element list
testSingleElement :: Test
testSingleElement = TestCase $ do
    let input = [42] :: [Int]
    let result = batcherSort (parallelStrategy 2) input
    assertEqual "Single element list should remain unchanged" [42] result

-- Test 3: Already sorted list
testAlreadySorted :: Test
testAlreadySorted = TestCase $ do
    let input = [1, 2, 3, 4, 5, 6, 7, 8] :: [Int]
    let result = batcherSort (parallelStrategy 2) input
    assertEqual "Already sorted list should remain sorted" [1, 2, 3, 4, 5, 6, 7, 8] result

-- Test 4: Reverse sorted list
testReverseSorted :: Test
testReverseSorted = TestCase $ do
    let input = [8, 7, 6, 5, 4, 3, 2, 1] :: [Int]
    let result = batcherSort (parallelStrategy 2) input
    assertEqual "Reverse sorted list should be sorted" [1, 2, 3, 4, 5, 6, 7, 8] result

-- Test 5: List with duplicates and random order
testDuplicatesAndRandom :: Test
testDuplicatesAndRandom = TestCase $ do
    let input = [5, 2, 8, 2, 9, 1, 5, 3] :: [Int]
    let result = batcherSort (parallelStrategy 2) input
    let expected = sort input  -- Use standard library sort for expected result
    assertEqual "List with duplicates should be sorted correctly" expected result

tests :: Test
tests = TestList [
    TestLabel "Test 1: Empty List" testEmptyList,
    TestLabel "Test 2: Single Element" testSingleElement,
    TestLabel "Test 3: Already Sorted" testAlreadySorted,
    TestLabel "Test 4: Reverse Sorted" testReverseSorted,
    TestLabel "Test 5: Duplicates and Random" testDuplicatesAndRandom
    ]

main :: IO ()
main = do
    putStrLn "Running Batcher Sort Tests..."
    putStrLn "=============================="
    results <- runTestTT tests
    putStrLn ""
    putStrLn "=============================="
    if errors results + failures results == 0
        then putStrLn "All tests passed!"
        else putStrLn "Some tests failed!"

