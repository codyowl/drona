module CPUBenchmark (runCPUBenchmark) where

import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTimeNSec)
import Text.Printf (printf)

isPrime :: Int -> Bool
isPrime n
    | n < 2     = False
    | otherwise = checkDivisor 2
    where
        checkDivisor d
            | d > n `div` d  = True
            | n `mod` d == 0 = False
            | otherwise      = checkDivisor (d + 1)

countPrimes :: Int -> Int
countPrimes limit =
    length (filter isPrime [2..limit])

runCPUBenchmark :: IO ()
runCPUBenchmark = do
    let limit = 1000000

    putStrLn "Drona CPU Benchmark"
    putStrLn "--------------------------"

    start <- getMonotonicTimeNSec
    result <- evaluate (countPrimes limit)
    end <- getMonotonicTimeNSec

    let seconds = fromIntegral (end - start) / 1000000000 :: Double

    putStrLn $ "Numbers tested : " ++ show (limit - 1)
    putStrLn $ "Primes found   : " ++ show result
    printf "Execution time : %.4f seconds\n" seconds