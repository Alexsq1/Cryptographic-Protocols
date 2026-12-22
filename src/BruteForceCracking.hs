-- | Naive algorithms for brute-force cracking certain algorithms
module BruteForceCracking(factor, semiprimeSeed, discreteLog, crackDiscreteLog) where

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

-- | Given g ^ a (mod p), g, p, returns the a
discreteLog :: Integer              -- ^ Power
                -> Integer          -- ^ Base
                -> Integer          -- ^ Modulo
                -> Integer

discreteLog gPOWa gg mm = go 0 (mod gPOWa mm) gg mm
    where
        go :: Integer -> Integer -> Integer -> Integer -> Integer
        go acc gPOW g m
            | acc > m = -1
            | powMod g acc m == gPOW = acc
            | otherwise = go (acc + 1) gPOW g m

crackDiscreteLog :: Int                     -- ^ Seed (for modulo)
                    -> Integer              -- ^ Base
                    -> Integer              -- ^ Exponent
                    -> (Integer, Integer)

crackDiscreteLog s b e = (secret, crack)
    where
        (p, _) = primeGeneration s s
        secret = powMod b e p
        crack = discreteLog secret b p

