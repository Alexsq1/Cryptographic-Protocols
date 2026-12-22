-- | Naive algorithms for brute-force cracking certain algorithms
module BruteForceCracking where

import ModularArithmetic

-- | Returns the prime factors of a number
factor :: Integer -> [Integer]
factor r
    | r <= 1 = [r]
    | even r = 2 : factor (r `div` 2)
    | otherwise = go r 3
    where
        go :: Integer -> Integer -> [Integer]
        go n acc
            | acc > ((floor . sqrt . fromIntegral) n) = [n]
            | n `mod` acc == 0 = acc : factor (n `div` acc)
            | otherwise = go n (acc + 2)

-- | Generate two primes from seed, multiplies them an factors the result.
-- Useful for seeing the difference of time of both operations.
semiprimeSeed :: Int -> Int -> (Integer, [Integer])
semiprimeSeed s1 s2 = (n , factor n)
    where
        (p1, p2) = primeGeneration s1 s2
        n = p1 * p2

