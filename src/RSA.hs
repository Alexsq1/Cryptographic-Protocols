-- | RSA cryptosystem.

module RSA(keyGeneration, encrypt, decrypt) where

import ModularArithmetic

-- | Generates public and secret key in the form (n, privateKey, secretKey)

keyGeneration :: Int                                     -- ^ First arbitrary index
                -> Int                                   -- ^ Second arbitrary index, should be different than first
                -> (Integer, Integer, Integer)
keyGeneration a b = (n , pk, inv varphi pk )
	    where
	    	(p,q) = primeGeneration a b
                n = p * q
                varphi = phi p q
                pk = [ k | k <- [2 .. varphi - 2], gcd k varphi == 1 ] !! (a + b)

phi :: Integer -> Integer -> Integer
phi p q 
    | isPrime p && isPrime q && gcd p q == 1 = (p-1) * (q-1)
    | otherwise = (p-1) * p
    -- wrong implementation, only working when p, q are primes

-- | Encryption (input ^ publicKey mod m)
encrypt :: Integer              -- ^ Input
        -> Integer              -- ^ Public key 
        -> Integer              -- ^ Modulo
        -> Integer
encrypt = powMod

-- | Decryption (input ^ secretKey mod m)
decrypt :: Integer              -- ^ Input
        -> Integer              -- ^ Secret key
        -> Integer              -- ^ Modulo
        -> Integer
decrypt = powMod
