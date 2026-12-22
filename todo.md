# Features:

- Sigma-protocols
- Eliptic curves

# PBT : start by correctness of all ciphers.

## Base 64: serial-deserial num-char inverses -> DONE
## Maybe needing an arbitrary for nums and strings in base64 -> DONE
## Caesar: correctness (same key) -> DONE
## Vigenere: correctness (same key) -> DONE
## RSA: correctness (same key) -> DONE
## DH: correctness (same key) -> DONE
## ElGammal: correctness (same key) -> DONE

## Mod arithm: 
- powmod equiv to other algs, correctness of div and conq -> DONE
- correctness of diophantic (g = gcd, equation), refactor gcd, inv -> DONE
- isPrime => primes contains it -> DONE
- phi correctness (num of primes, using takeWhile)?

## Brute force cracking:
- Factor semiprimes
- Discrete logarithm
