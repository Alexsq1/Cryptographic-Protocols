-- | ElGammal cryptosystem.

module ElGammal(keyGeneration, encrypt, decrypt) where

import ModularArithmetic

-- | Generates public key in the form (g, p, g ^ sk), where sk is the secret key
keyGeneration :: (Int, Integer)                     -- ^ Random numbers for prime and base generation
                -> Integer                          -- ^ Selected secret key
                -> (Integer, Integer, Integer)

keyGeneration (primeGen, gPrev) sKey 

        -- g=0 fails, g=1 is insecure because c=m
    | g <= 1 = keyGeneration (primeGen + 1, gPrev + 1) sKey
    | otherwise = (g, p, ga)
    where
        (p, _) = primeGeneration primeGen primeGen

        g = (abs gPrev) `mod` p
        ga = powMod g sKey p


-- | Encryption: (c1, c2) := ( g ^ seed (mod p) , ga ^ seed * message (mod p))
encrypt :: Integer                          -- ^ Seed
            -> (Integer, Integer, Integer)  -- ^ Public key (g, p, ga)
            -> Integer                      -- Message (insecure when m = 0 (mod p))
            -> (Integer, Integer)

encrypt seed (g, p, ga) m = (powMod g b p , (powMod ga b p) * m2 `mod` p )
    where
        m2 = m `mod` p
        b = abs seed `mod` p

-- | Decryption: m := inv(c1 ^ sk) * c2
decrypt :: (Integer, Integer, Integer)          -- ^ Public key (g, p, ga)
            -> Integer                          -- ^ Secret key
            -> (Integer, Integer)               -- ^ Cipher (c1, c2)
            -> Integer

decrypt (_, p, _) sk (c1, c2) = ((inv p c1sk) * c2) `mod` p
    where
        c1sk = powMod c1 sk p

{- 
  Proof of correctness:
  Public key = (g, p, g ^ a (mod p))
  Secret key = a

  Cipher: 
  (c1, c2) := (g ^ b (mod p) , ((g ^ a) ^ b ) * m (mod p))

  Decipher: 
  m := ((c1 ^ a) ^ (-1)) * c2 (mod p)

  Proof:
  ((c1 ^ a) ^ (-1)) * c2 (mod p) = 
  (( [g ^ b (mod p) ] ^ a) ^ (-1)) * (((g ^ a) ^ b ) * m (mod p)) (mod p) = 
  ( (g ^ b ) ^ a) ^ (-1) * ((g ^ a) ^ b ) * m (mod p) = 
  inv (g ^ (a * b)) * g ^ (a * b) * m  (mod p) = 
  m (mod p)

 -}

