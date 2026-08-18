{-# LANGUAGE BangPatterns #-}

-- | Pollard p-1 法。p-1 が滑らかな素因数を安価に回収する。
module Factor.PMinus1 (pollardPm1) where

import Data.Array.Unboxed (UArray, bounds, (!))
import qualified Data.IntMap.Strict as IM
import GHC.Clock (getMonotonicTime)

import Factor.Arith (bitLength, powMod)
import Factor.Primes (smallPrimesList)
import Factor.Types (Deadline)

-- | @pollardPm1 n b1 s2primes deadline@。
--   s2primes は (b1, b2] の素数表（stage 2 用、空なら stage 1 のみ）。
pollardPm1 :: Integer -> Int -> UArray Int Int -> Deadline -> IO (Maybe Integer)
pollardPm1 n b1 s2primes deadline
  | n < 4     = return Nothing
  | otherwise = stage1 2 chunks
  where
    expired = (> deadline) <$> getMonotonicTime

    -- p^e <= b1 となる最大の素数冪たち
    primePowers = [ maxPow p p | p <- takeWhile (<= b1) smallPrimesList ]
    maxPow p acc = if acc <= b1 `div` p then maxPow p (acc * p) else acc

    -- 指数をまとめて 1 回の powMod にする（GMP のスライディングウィンドウを活かす）
    chunks = chunkUp primePowers 1
    chunkUp [] acc = [acc | acc > 1]
    chunkUp (pe:rest) acc =
      let acc' = acc * toInteger pe
      in if bitLength acc' > 32768 then acc' : chunkUp rest 1 else chunkUp rest acc'

    stage1 !a [] = do
      let g = gcd (a - 1) n
      if g > 1 && g < n then return (Just g)
        else if g == n then return Nothing
        else stage2 a
    stage1 !a (e:es) = do
      let a' = powMod a e n
          g  = gcd (a' - 1) n
      if g > 1 && g < n then return (Just g) else do
        done <- expired
        if done then return Nothing else stage1 a' es

    -- stage 2: (b1, b2] の素数 q について a^q - 1 を積んで一括 gcd
    stage2 !a
      | hi < lo   = return Nothing
      | otherwise = do
          let a2 = powMod a 2 n
              gapPow = IM.fromList (buildGaps a2 2 a2 [])
              q0 = toInteger (s2primes ! lo)
              v0 = powMod a q0 n
          loop (lo + 1) q0 v0 ((v0 - 1) `mod` n) gapPow
      where
        (lo, hi) = bounds s2primes
        -- 偶数ギャップ 2,4,...,512 に対する a^gap を前計算
        buildGaps _  gp _   acc | gp > 512 = acc
        buildGaps a2 gp cur acc =
          let cur' = if gp == 2 then a2 else cur * a2 `mod` n
          in buildGaps a2 (gp + 2) cur' ((gp, cur') : acc)

        loop !i !prev !val !acc gapPow
          | i > hi = finish acc
          | otherwise =
              let q   = toInteger (s2primes ! i)
                  d   = fromInteger (q - prev) :: Int
                  val' = case IM.lookup d gapPow of
                           Just gp -> val * gp `mod` n
                           Nothing -> powMod a q n
                  acc' = acc * ((val' - 1) `mod` n) `mod` n
              in if (i - lo) `mod` 8192 == 0
                   then do
                     let g = gcd acc' n
                     if g > 1 && g < n then return (Just g) else do
                       done <- expired
                       if done then return Nothing
                               else loop (i + 1) q val' acc' gapPow
                   else loop (i + 1) q val' acc' gapPow

        finish acc =
          let g = gcd acc n
          in return (if g > 1 && g < n then Just g else Nothing)
