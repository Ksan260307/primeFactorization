{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | 多倍長整数まわりの基本演算。
--   可能な場合は ghc-bignum (GMP) の実装に直接落とす。
module Factor.Arith
  ( -- * モジュラ演算
    powMod
  , invMod
  , invModInt
    -- * 根・冪
  , bitLength
  , isqrt
  , isSquare
  , iroot
  , exactRoot
  , perfectPower
    -- * 平方剰余
  , jacobi
  , sqrtMod
    -- * 乱数 (splitmix64)
  , Gen
  , mkGen
  , nextWord
  , randomR
  , splitGen
  ) where

import Data.Bits
import Data.List (foldl')
import Data.Word (Word64)
import GHC.Num.Integer (integerPowMod#, integerRecipMod#)
import Numeric.Natural (Natural)

-- ---------------------------------------------------------------------------
-- モジュラ演算
-- ---------------------------------------------------------------------------

-- | @powMod b e m@ = b^e mod m （GMP の mpz_powm を使用）。
powMod :: Integer -> Integer -> Integer -> Integer
powMod b e m
  | m <= 0    = error "powMod: modulus must be positive"
  | m == 1    = 0
  | e < 0     = case invMod b m of
      Just bi -> powMod bi (negate e) m
      Nothing -> error "powMod: base is not invertible"
  | otherwise = case integerPowMod# b e (fromInteger m :: Natural) of
      (# r | #)  -> toInteger r
      (# | () #) -> powModRef b e m

-- | 保険用の素朴な冪剰余（GMP 側が失敗した場合のみ使用）。
powModRef :: Integer -> Integer -> Integer -> Integer
powModRef b0 e0 m = go (b0 `mod` m) e0 1
  where
    go !_ 0 !acc = acc
    go !b !e !acc =
      let acc' = if odd e then acc * b `mod` m else acc
      in go (b * b `mod` m) (e `shiftR` 1) acc'

-- | モジュラ逆元。存在しなければ Nothing。
invMod :: Integer -> Integer -> Maybe Integer
invMod a m
  | m <= 0    = Nothing
  | otherwise = case integerRecipMod# a (fromInteger m :: Natural) of
      (# r | #)  -> Just (toInteger r)
      (# | () #) -> Nothing

-- | Int 版モジュラ逆元（拡張ユークリッド互除法）。0 <= 結果 < m。
invModInt :: Int -> Int -> Int
invModInt a0 m = go (a0 `mod` m) m 1 0
  where
    go !a !b !x !y
      | a == 0    = 0                   -- 逆元なし（呼び出し側で保証する前提）
      | a == 1    = x `mod` m
      | otherwise = let q = b `div` a
                    in go (b - q * a) a (y - q * x) x

-- ---------------------------------------------------------------------------
-- 根・冪
-- ---------------------------------------------------------------------------

-- | |n| のビット長。
bitLength :: Integer -> Int
bitLength = go 0 . abs
  where
    limb :: Integer
    limb = bit 64
    go :: Int -> Integer -> Int
    go !acc 0 = acc
    go !acc n
      | n < limb  = acc + (64 - countLeadingZeros (fromInteger n :: Word64))
      | otherwise = go (acc + 64) (n `shiftR` 64)

-- | 整数平方根（floor）。Newton 法。
isqrt :: Integer -> Integer
isqrt n
  | n < 0     = error "isqrt: negative argument"
  | n < 2     = n
  | otherwise = go (bit (bitLength n `div` 2 + 1))
  where
    go !x = let y = (x + n `div` x) `div` 2
            in if y < x then go y else x

-- | 平方数判定。まず 64/63/65/11 を法とする剰余で 99.7% を弾いてから
--   平方根を計算する（Fermat 法のループが劇的に速くなる）。
isSquare :: Integer -> Bool
isSquare n
  | n < 0 = False
  | otherwise =
      testBit mask64 (fromInteger (n `mod` 64))
        && testBit mask63 (fromInteger (n `mod` 63))
        && testBit mask65 (fromInteger (n `mod` 65))
        && testBit mask11 (fromInteger (n `mod` 11))
        && (let r = isqrt n in r * r == n)

sqMask :: Int -> Integer
sqMask m = foldl' (\acc i -> setBit acc ((i * i) `mod` m)) 0 [0 .. m - 1]

mask64, mask63, mask65, mask11 :: Integer
mask64 = sqMask 64
mask63 = sqMask 63
mask65 = sqMask 65
mask11 = sqMask 11
{-# NOINLINE mask64 #-}
{-# NOINLINE mask63 #-}
{-# NOINLINE mask65 #-}
{-# NOINLINE mask11 #-}

-- | 整数 k 乗根（floor）。
iroot :: Int -> Integer -> Integer
iroot k n
  | k <= 0    = error "iroot: exponent must be positive"
  | n < 0     = error "iroot: negative argument"
  | k == 1    = n
  | n < 2     = n
  | otherwise = go (bit (bitLength n `div` k + 1))
  where
    k' = toInteger k
    go !x = let x' = ((k' - 1) * x + n `div` (x ^ (k - 1))) `div` k'
            in if x' < x then go x' else x

-- | ちょうど k 乗になっていれば根を返す。
exactRoot :: Int -> Integer -> Maybe Integer
exactRoot k n =
  let r = iroot k n
  in if r ^ k == n then Just r else Nothing

-- | n が完全冪 b^e (e > 1) なら (b, e) を返す。
perfectPower :: Integer -> Maybe (Integer, Int)
perfectPower n
  | n < 4     = Nothing
  | otherwise = go (takeWhile (<= maxE) primeExps)
  where
    maxE = bitLength n
    go []     = Nothing
    go (e:es) = case exactRoot e n of
      Just r  -> Just (r, e)
      Nothing -> go es
    primeExps = 2 : filter isP [3,5 .. 1024]
    isP p = all (\d -> p `mod` d /= 0) (takeWhile (\d -> d * d <= p) (2 : [3,5 ..]))

-- ---------------------------------------------------------------------------
-- 平方剰余
-- ---------------------------------------------------------------------------

-- | Jacobi 記号 (a/n)。n は正の奇数。
jacobi :: Integer -> Integer -> Int
jacobi a0 n0
  | n0 <= 0 || even n0 = error "jacobi: modulus must be a positive odd integer"
  | otherwise          = go (a0 `mod` n0) n0 1
  where
    go !a !n !acc
      | a == 0    = if n == 1 then acc else 0
      | otherwise =
          let (a1, t) = strip a (0 :: Int)
              acc1 = if odd t && (n `mod` 8 == 3 || n `mod` 8 == 5)
                       then negate acc else acc
              acc2 = if a1 `mod` 4 == 3 && n `mod` 4 == 3
                       then negate acc1 else acc1
          in go (n `mod` a1) a1 acc2
    strip !x !t
      | even x    = strip (x `shiftR` 1) (t + 1)
      | otherwise = (x, t)

-- | 奇素数 p を法とする平方根（Tonelli-Shanks）。
sqrtMod :: Integer -> Integer -> Maybe Integer
sqrtMod a0 p
  | p == 2          = Just (a0 `mod` 2)
  | a == 0          = Just 0
  | jacobi a p /= 1 = Nothing
  | p `mod` 4 == 3  = Just (powMod a ((p + 1) `div` 4) p)
  | otherwise       = Just tonelli
  where
    a = a0 `mod` p
    (q, s) = strip (p - 1) (0 :: Int)
    strip !x !e | even x    = strip (x `shiftR` 1) (e + 1)
                | otherwise = (x, e)
    z = head [ zz | zz <- [2 ..], jacobi zz p == -1 ]
    tonelli = loop s (powMod z q p) (powMod a q p) (powMod a ((q + 1) `div` 2) p)
    loop !m !c !t !r
      | t == 1    = r
      | otherwise =
          let i  = leastI 1 (t * t `mod` p)
              b  = powMod c (bit (m - i - 1)) p
              b2 = b * b `mod` p
          in loop i b2 (t * b2 `mod` p) (r * b `mod` p)
      where
        leastI !i !tt | tt == 1   = i
                      | otherwise = leastI (i + 1) (tt * tt `mod` p)

-- ---------------------------------------------------------------------------
-- 乱数（splitmix64: 外部依存を避けるための自前実装）
-- ---------------------------------------------------------------------------

newtype Gen = Gen Word64

mkGen :: Word64 -> Gen
mkGen = Gen

nextWord :: Gen -> (Word64, Gen)
nextWord (Gen s) =
  let s' = s + 0x9e3779b97f4a7c15
      z0 = s'
      z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
      z3 = z2 `xor` (z2 `shiftR` 31)
  in (z3, Gen s')

-- | ワーカーごとに独立した系列を作る。
splitGen :: Int -> Gen -> Gen
splitGen i (Gen s) = Gen (s + 0x2545f4914f6cdd1d * fromIntegral (i + 1))

randomBits :: Int -> Gen -> (Integer, Gen)
randomBits nb g0 = go ((nb + 63) `div` 64) 0 g0
  where
    go :: Int -> Integer -> Gen -> (Integer, Gen)
    go 0 !acc g = (acc, g)
    go k !acc g = let (w, g') = nextWord g
                  in go (k - 1) ((acc `shiftL` 64) .|. toInteger w) g'

-- | 閉区間 [lo, hi] の（十分に一様な）乱数。
randomR :: (Integer, Integer) -> Gen -> (Integer, Gen)
randomR (lo, hi) g
  | hi <= lo  = (lo, g)
  | otherwise = let range   = hi - lo + 1
                    (x, g') = randomBits (bitLength range + 64) g
                in (lo + x `mod` range, g')
