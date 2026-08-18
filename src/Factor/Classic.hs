{-# LANGUAGE BangPatterns #-}

-- | 古典的な軽量手法: 試し割り / Fermat 法 / Pollard rho (Brent 改良版)。
module Factor.Classic
  ( trialDivision
  , fermat
  , pollardRho
  ) where

import GHC.Clock (getMonotonicTime)

import Factor.Arith (Gen, isSquare, isqrt, randomR)
import Factor.Primes (isPrime, smallPrimesList)
import Factor.Types (Deadline)

-- | 10^6 以下の素因数をすべて剥がす。(見つけた素因数, 残り) を返す。
trialDivision :: Integer -> ([Integer], Integer)
trialDivision n0
  | n0 <= 1   = ([], n0)
  | otherwise = go smallPrimesList n0 []
  where
    go [] n acc = (reverse acc, n)
    go (p0:ps) n acc
      | n == 1     = (reverse acc, 1)
      | p * p > n  = (reverse acc, n)          -- 残りは素数
      | r == 0     = let (n', k) = divOut n p 0
                         acc'    = replicate k p ++ acc
                     in if n' == 1 || isPrime n'
                          then (reverse (if n' == 1 then acc' else n' : acc'), 1)
                          else go ps n' acc'
      | otherwise  = go ps n acc
      where
        p = toInteger p0
        r = n `mod` p
    divOut !n !p !k
      | n `mod` p == 0 = divOut (n `div` p) p (k + 1)
      | otherwise      = (n, k :: Int)

-- | Fermat 法。2 つの因数が近いときだけ一撃で決まる。
fermat :: Int -> Integer -> Maybe Integer
fermat maxIters n
  | n <= 3    = Nothing
  | even n    = Just 2
  | isSquare n = Just (isqrt n)
  | otherwise = go (isqrt n + 1) maxIters
  where
    go !a !k
      | k <= 0 = Nothing
      | isSquare b2 =
          let f = a - isqrt b2
          in if f > 1 && f < n then Just f else next
      | otherwise = next
      where
        b2   = a * a - n
        next = go (a + 1) (k - 1)

-- | Pollard rho（Brent 改良 + バッチ gcd）。~20 桁程度の因数まで高速。
pollardRho :: Integer -> Gen -> Deadline -> IO (Maybe Integer)
pollardRho n gen deadline
  | n `mod` 2 == 0 = return (Just 2)
  | n `mod` 3 == 0 = return (Just 3)
  | n < 5          = return Nothing
  | otherwise      = attempt gen
  where
    batchSize = 256 :: Int

    f !c !y = (y * y + c) `mod` n

    expired = do
      t <- getMonotonicTime
      return (t > deadline)

    attempt g0 = do
      done <- expired
      if done then return Nothing else do
        let (c, g1)  = randomR (1, n - 1) g0
            (y0, g2) = randomR (2, n - 1) g1
        r <- outer c y0 1 1
        case r of
          Just d | d > 1 && d < n -> return (Just d)
          _                       -> attempt g2

    -- r を倍々にしながら探索する外側ループ
    outer !c !y !r !q = do
      done <- expired
      if done then return Nothing else do
        let x  = y
            y1 = iterF c y r
        case inner c x y1 q 0 r y1 of
          (g, y2, q2, ys)
            | g == 1    -> outer c y2 (r * 2) q2
            | g < n     -> return (Just g)
            | otherwise -> return (backtrack c x ys)

    iterF !c !y !k
      | k <= (0 :: Int) = y
      | otherwise       = iterF c (f c y) (k - 1)

    -- batchSize 個ずつ差を掛け合わせ、まとめて gcd を取る
    inner !c !x !y !q !k !r !ys
      | k >= r    = (1, y, q, ys)
      | otherwise =
          let cnt      = min batchSize (r - k)
              (y', q') = batch c x y q cnt
              g        = gcd q' n
          in if g /= 1
               then (g, y', q', y)
               else inner c x y' q' (k + batchSize) r y

    batch !_ !_ !y !q 0 = (y, q)
    batch !c !x !y !q i =
      let y' = f c y
          q' = q * ((x - y') `mod` n) `mod` n
      in batch c x y' q' (i - 1 :: Int)

    -- gcd が n になってしまった場合、1 ステップずつ戻して真の因数を探す
    backtrack !c !x !ys0 = go ys0 (0 :: Int)
      where
        go !z !i
          | i > 1000000 = Nothing
          | otherwise =
              let z' = f c z
                  g  = gcd (abs (x - z')) n
              in if g == 1 then go z' (i + 1)
                 else if g < n then Just g else Nothing
