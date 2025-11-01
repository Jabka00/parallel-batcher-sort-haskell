{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Parallel.Strategies
import System.IO
import Data.List (splitAt)
import Control.DeepSeq
import GHC.Conc (setNumCapabilities)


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

main :: IO ()
main = do
    putStrLn "=== Parallel Batcher's Odd-Even Mergesort ==="
    putStrLn ""
    
    putStr "Enter number of threads (k): "
    hFlush stdout
    kStr <- getLine
    let k = case reads kStr :: [(Int, String)] of
            [(n, "")] | n > 0 -> n
            _ -> 0
    
    if k <= 0
        then do
            putStrLn "Error: Number of threads must be a positive integer!"
            return ()
        else do
            setNumCapabilities k  
            putStrLn $ "Using " ++ show k ++ " thread(s)"
            
            putStr "Enter array elements (space-separated integers): "
            hFlush stdout
            input <- getLine
            
            let wordsList = words input
                array = map read wordsList :: [Int]
            
            if null array
                then do
                    putStrLn "Error: Empty array! Using default [5, 2, 8, 1, 9, 3]"
                    testSort k [5, 2, 8, 1, 9, 3]
                else do
                    putStrLn $ "\nOriginal array: " ++ show array
                    testSort k array

testSort :: Int -> [Int] -> IO ()
testSort k array = do
    let strat = parallelStrategy k
    
    let sorted = batcherSort strat array
    
    let !sorted' = sorted `deepseq` sorted
    
    putStrLn $ "Sorted array: " ++ show sorted'
    
    let isSorted = and $ zipWith (<=) sorted' (tail sorted')
    putStrLn $ "Correctly sorted: " ++ show isSorted
    putStrLn "\nDone!"
