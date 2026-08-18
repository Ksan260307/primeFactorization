{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}

-- | 素数表（篩）と素数判定（Baillie-PSW）。
module Factor.Primes
  ( -- * 素数表
    smallPrimeLimit
  , smallPrimes
  , smallPrimesList
  , primesUpTo
  , primesInRange
    -- * 素数判定
  , isPrime
  , millerRabin
  , lucasStrong
  ) where

import Control.Monad (forM_, when)
import Data.Array.ST (newArray, readArray, writeArray, runSTUArray)
import Data.Array.Unboxed (UArray, listArray, assocs, elems)
import Data.Bits (shiftR, testBit)

import Factor.Arith (bitLength, isSquare, jacobi, powMod)

-- ---------------------------------------------------------------------------
-- 篩
-- ---------------------------------------------------------------------------

-- | 前計算しておく小さい素数の上限。
smallPrimeLimit :: Int
smallPrimeLimit = 1000000

-- | 10^6 以下の素数（78498 個）。CAF なのでプロセス内で一度だけ計算される。
smallPrimes :: UArray Int Int
smallPrimes = primesUpTo smallPrimeLimit
{-# NOINLINE smallPrimes #-}

smallPrimesList :: [Int]
smallPrimesList = elems smallPrimes
{-# NOINLINE smallPrimesList #-}

-- | エラトステネスの篩で limit 以下の素数を返す。
primesUpTo :: Int -> UArray Int Int
primesUpTo limit
  | limit < 2 = listArray (0, -1) []
  | otherwise = listArray (0, length ps - 1) ps
  where
    ps = [ i | (i, True) <- assocs sieve ]
    sieve :: UArray Int Bool
    sieve = runSTUArray $ do
      a <- newArray (0, limit) True
      writeArray a 0 False
      writeArray a 1 False
      forM_ [2 .. isqrtInt limit] $ \p -> do
        isp <- readArray a p
        when isp $ forM_ [p * p, p * p + p .. limit] $ \j -> writeArray a j False
      return a

isqrtInt :: Int -> Int
isqrtInt n
  | n < 2     = n
  | otherwise = go (floor (sqrt (fromIntegral n :: Double)) + 2)
  where
    go k | k * k > n = go (k - 1)
         | otherwise = k

-- | 区間 (lo, hi] の素数を区間篩で列挙する。
primesInRange :: Int -> Int -> UArray Int Int
primesInRange lo0 hi
  | hi < 2 || hi < lo = listArray (0, -1) []
  | otherwise         = listArray (0, length ps - 1) ps
  where
    lo = max 2 (lo0 + 1)
    segSize = 1048576 :: Int
    ps = concatMap segment [lo, lo + segSize .. hi]
    segment s =
      let e  = min hi (s + segSize - 1)
          sz = e - s + 1
          arr :: UArray Int Bool
          arr = runSTUArray $ do
            a <- newArray (0, sz - 1) True
            forM_ (takeWhile (\p -> p * p <= e) smallPrimesList) $ \p -> do
              let start = max (p * p) (((s + p - 1) `div` p) * p)
              forM_ [start, start + p .. e] $ \j ->
                writeArray a (j - s) False
            return a
      in [ s + i | (i, True) <- assocs arr ]

-- ---------------------------------------------------------------------------
-- 素数判定 (Baillie-PSW)
-- ---------------------------------------------------------------------------

firstPrimes :: [Integer]
firstPrimes =
  [ 2,3,5,7,11,13,17,19,23,29,31,37,41,43,47,53,59,61,67,71,73,79,83,89,97
  , 101,103,107,109,113,127,131,137,139,149,151,157,163,167,173,179,181,191
  , 193,197,199,211,223,227,229,233,239,241,251,257,263,269,271,277,281,283
  , 293,307,311,313,317,331,337,347,349,353,359,367,373,379,383,389,397,401 ]

-- | Baillie-PSW 素数判定。2^64 未満では決定的、それ以上でも既知の反例はない。
isPrime :: Integer -> Bool
isPrime n
  | n < 2                                  = False
  | n `elem` firstPrimes                   = True
  | any (\p -> n `mod` p == 0) firstPrimes = False
  | n < 3215031751                         = all (millerRabin n) [2, 3, 5, 7]
  | otherwise = millerRabin n 2 && millerRabin n 3 && lucasStrong n

-- | 底 a による強フェルマーテスト（Miller-Rabin）。
millerRabin :: Integer -> Integer -> Bool
millerRabin n a0
  | n < 3 || even n = n == 2
  | a == 0          = True
  | otherwise       = start
  where
    a = a0 `mod` n
    (d, s) = strip (n - 1) (0 :: Int)
    strip !x !e | even x    = strip (x `shiftR` 1) (e + 1)
                | otherwise = (x, e)
    start = let x = powMod a d n
            in x == 1 || x == n - 1 || loop (s - 1) x
    loop 0 _ = False
    loop k x = let x' = x * x `mod` n
               in x' == n - 1 || loop (k - 1 :: Int) x'

-- | 強 Lucas 擬素数テスト（Selfridge の方法 A で D を選ぶ）。
lucasStrong :: Integer -> Bool
lucasStrong n
  | n < 3      = n == 2
  | even n     = False
  | isSquare n = False               -- 平方数だと D が見つからない
  | otherwise  = maybe False test (findD dSeq)
  where
    dSeq = [ sg * m | (sg, m) <- zip (cycle [1, -1]) [5, 7 ..] ]
    findD ds0 = goD ds0 (0 :: Int)
    goD [] _ = Nothing
    goD (d:ds) k
      | k > 200                    = Nothing   -- 事実上あり得ない（平方数は除外済み）
      | j == -1                    = Just d
      | j == 0 && d `mod` n /= 0   = Nothing   -- gcd(|D|, n) > 1 なので合成数
      | otherwise                  = goD ds (k + 1)
      where j = jacobi (d `mod` n) n
    strip !x !e | even x    = strip (x `shiftR` 1) (e + 1)
                | otherwise = (x, e :: Int)
    test d =
      let p = 1
          q = (1 - d) `div` 4
          (dOdd, s) = strip (n + 1) 0
          (u, v, qk) = lucasUV n d p q dOdd
      in u == 0 || v == 0 || vLoop (s - 1) v qk
    vLoop 0 _ _ = False
    vLoop k v qk =
      let v'  = (v * v - 2 * qk) `mod` n
          qk' = qk * qk `mod` n
      in v' == 0 || vLoop (k - 1 :: Int) v' qk'

-- | Lucas 列 (U_k, V_k, Q^k) mod n を二進法で計算する。
lucasUV :: Integer -> Integer -> Integer -> Integer
        -> Integer -> (Integer, Integer, Integer)
lucasUV n d p q k = go (bitLength k - 2) 1 (p `mod` n) (q `mod` n)
  where
    half x = if even x then x `div` 2 else (x + n) `div` 2
    go i !u !v !qk
      | i < 0 = (u, v, qk)
      | otherwise =
          let u2  = u * v `mod` n
              v2  = (v * v - 2 * qk) `mod` n
              qk2 = qk * qk `mod` n
          in if testBit k i
               then let u' = half ((p * u2 + v2) `mod` n)
                        v' = half ((d * u2 + p * v2) `mod` n)
                    in go (i - 1) (u' `mod` n) (v' `mod` n) (qk2 * q `mod` n)
               else go (i - 1) u2 v2 qk2
