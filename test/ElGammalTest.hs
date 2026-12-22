module ElGammalTest(elGammalTest) where

import Test.QuickCheck
import ElGammal


elGammalTest :: IO ()
elGammalTest = do 
          putStrLn "\nTesting ElGammal:"
          quickCheck (elGammalCorrectness)

-- | ElGammal Correctness: 
elGammalCorrectness :: (Int, Integer) -> Integer -> Integer -> Integer -> Property
elGammalCorrectness seedKG sk seedEncrypt m = 
                            m >= 0 ==> decrypt pk sk (encrypt seedEncrypt pk m) === m `mod` p

    where
    	pk = keyGeneration seedKG sk
        (_, p, _) = pk

