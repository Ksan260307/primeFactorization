{-# LANGUAGE BangPatterns #-}

-- | 楕円曲線法 ECM（Montgomery 曲線・XZ 座標）。
--
--   stage 1 は Montgomery ladder、stage 2 は baby-step/giant-step による
--   標準的な continuation。曲線ごとに完全独立なので並列化は Engine 側で行う。
module Factor.ECM
  ( EcmSetup(..)
  , mkSetup
  , ecmCurve
  , ecmSchedule
  , b2ForB1
  ) where

import Data.Array (Array, listArray, (!))
import Data.Array.Unboxed (UArray, bounds)
import qualified Data.Array.Unboxed as U
import Data.Bits (testBit)

import Factor.Arith (bitLength, invMod, isqrt)
import Factor.Primes (primesInRange, smallPrimesList)

-- | B1 レベルごとに 1 度だけ作る前計算データ。全ワーカーで共有する。
data EcmSetup = EcmSetup
  { esN  :: !Integer            -- ^ 分解対象
  , esB1 :: !Int
  , esB2 :: !Int
  , esK  :: !Integer            -- ^ stage 1 の乗数 Π p^e (p^e <= B1)
  , esS2 :: !(UArray Int Int)   -- ^ (B1, B2] の素数表
  }

-- | ECM のスケジュール: (B1, その段で試す曲線数, 到達目安の桁数)。
ecmSchedule :: [(Int, Int, Int)]
ecmSchedule =
  [ (2000,        30, 15)
  , (11000,       90, 20)
  , (50000,      300, 25)
  , (250000,     700, 30)
  , (1000000,   1800, 35)
  , (3000000,   5000, 40)
  , (11000000, 10000, 45)
  , (43000000, 20000, 50)
  ]

b2ForB1 :: Int -> Int
b2ForB1 b1 = min (50 * b1) 50000000

mkSetup :: Integer -> Int -> EcmSetup
mkSetup n b1 = EcmSetup
  { esN  = n
  , esB1 = b1
  , esB2 = b2
  , esK  = stage1Multiplier b1
  , esS2 = primesInRange b1 b2
  }
  where b2 = b2ForB1 b1

-- | k = Π p^e (p^e <= B1)
stage1Multiplier :: Int -> Integer
stage1Multiplier b1 = product [ toInteger (maxPow p p) | p <- takeWhile (<= b1) smallPrimesList ]
  where maxPow p acc = if acc <= b1 `div` p then maxPow p (acc * p) else acc

-- ---------------------------------------------------------------------------
-- Montgomery 曲線の XZ 演算
-- ---------------------------------------------------------------------------

type Pt = (Integer, Integer)

{-# INLINE xDbl #-}
xDbl :: Integer -> Integer -> Pt -> Pt
xDbl n a24 (x, z) =
  let s = x + z
      t = s * s `mod` n
      r = x - z
      u = r * r `mod` n
      x2 = t * u `mod` n
      w = (t - u) `mod` n
      z2 = w * ((u + a24 * w) `mod` n) `mod` n
  in (x2, z2)

{-# INLINE xAdd #-}
xAdd :: Integer -> Pt -> Pt -> Pt -> Pt
xAdd n (xp, zp) (xq, zq) (xd, zd) =
  let t = (xp - zp) * (xq + zq) `mod` n
      u = (xp + zp) * (xq - zq) `mod` n
      s = t + u
      d = t - u
      x3 = zd * s `mod` n * s `mod` n
      z3 = xd * d `mod` n * d `mod` n
  in (x3, z3)

-- | k*P を Montgomery ladder で求める。
ladder :: Integer -> Integer -> Integer -> Pt -> Pt
ladder n a24 k p0
  | k <= 0    = (0, 0)
  | k == 1    = p0
  | otherwise = go (bitLength k - 2) p0 (xDbl n a24 p0)
  where
    go i !q0 !q1
      | i < 0 = q0
      | testBit k i = go (i - 1) (xAdd n q0 q1 p0) (xDbl n a24 q1)
      | otherwise   = go (i - 1) (xDbl n a24 q0)   (xAdd n q0 q1 p0)

-- ---------------------------------------------------------------------------
-- 1 曲線分の ECM
-- ---------------------------------------------------------------------------

-- | 与えられた sigma（Suyama パラメトリゼーション）で 1 曲線試す。
ecmCurve :: EcmSetup -> Integer -> Maybe Integer
ecmCurve es sigma
  | sigma < 6 = Nothing
  | g0 /= 1   = if g0 /= n then Just g0 else Nothing
  | otherwise = case invMod den n of
      Nothing -> Nothing
      Just di ->
        let a24 = num * di `mod` n
            p0  = (u * u `mod` n * u `mod` n, v * v `mod` n * v `mod` n)
            p1  = ladder n a24 (esK es) p0
            g1  = gcd (snd p1) n
        in if g1 > 1 && g1 < n then Just g1
           else if g1 == n then Nothing
           else stage2 es a24 p1
  where
    n   = esN es
    u   = (sigma * sigma - 5) `mod` n
    v   = 4 * sigma `mod` n
    vu  = (v - u) `mod` n
    num = vu * vu `mod` n * vu `mod` n * ((3 * u + v) `mod` n) `mod` n
    den = 16 * u `mod` n * u `mod` n * u `mod` n * v `mod` n
    g0  = gcd den n

-- | stage 2（BSGS 版 continuation）。
--   Q = stage1 の結果点として、(B1,B2] の素数 q ごとに
--   x(aDQ)*z(bQ) - x(bQ)*z(aDQ)  （q = aD - b）を掛け合わせ、最後に gcd を取る。
stage2 :: EcmSetup -> Integer -> Pt -> Maybe Integer
stage2 es a24 q0
  | d < 2       = Nothing
  | hi < lo     = Nothing
  | aMax < aMin = Nothing
  | otherwise   = loop lo 1 (0 :: Int)
  where
    n  = esN es
    b1 = esB1 es
    b2 = esB2 es
    s2 = esS2 es
    (lo, hi) = bounds s2
    d = fromInteger (isqrt (toInteger b2)) :: Int

    -- baby steps: b*Q  (b = 1..d)
    babies :: Array Int Pt
    babies = listArray (1, d) [ babyAt i | i <- [1 .. d] ]
    babyAt 1 = q0
    babyAt 2 = xDbl n a24 q0
    babyAt i = xAdd n (babies ! (i - 1)) q0 (babies ! (i - 2))

    -- giant steps: a*D*Q  (a = aMin..aMax)
    aMin = b1 `div` d + 1
    aMax = b2 `div` d + 1
    tp = ladder n a24 (toInteger d) q0
    giants :: Array Int Pt
    giants = listArray (aMin, aMax) [ giantAt i | i <- [aMin .. aMax] ]
    giantAt i
      | i == aMin     = ladder n a24 (toInteger aMin) tp
      | i == aMin + 1 = ladder n a24 (toInteger (aMin + 1)) tp
      | otherwise     = xAdd n (giants ! (i - 1)) tp (giants ! (i - 2))

    loop !i !acc !cnt
      | i > hi = finish acc
      | otherwise =
          let q = s2 U.! i
              a = q `div` d + 1
              b = a * d - q
          in if b < 1 || b > d || a < aMin || a > aMax
               then loop (i + 1) acc cnt
               else
                 let (ax, az) = giants ! a
                     (bx, bz) = babies ! b
                     acc' = acc * ((ax * bz - bx * az) `mod` n) `mod` n
                 in if cnt /= 0 && cnt `mod` 4096 == 0
                      then case check acc' of
                             Just f  -> Just f
                             Nothing -> loop (i + 1) acc' (cnt + 1)
                      else loop (i + 1) acc' (cnt + 1)

    check acc = let g = gcd acc n in if g > 1 && g < n then Just g else Nothing
    finish acc = check acc
