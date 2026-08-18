{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}

-- | 自己初期化二次篩 (Self-Initializing Quadratic Sieve, SIQS)。
--
--   Python 版が SymPy に丸投げしていた「中規模の残り」を自前で仕上げるための
--   実装。ECM の計算量が「最小素因数の大きさ」に依存するのに対し、二次篩は
--   「合成数全体の桁数」だけで決まるため、RSA 型の硬い半素数に対しては
--   こちらが唯一の現実的な武器になる。
--
--   構成:
--     * Knuth-Schroeppel 乗数選択
--     * 因数基底は (N|p)=1 の素数のみ
--     * a = q_1...q_s（FB 中の素数の積）と 2^(s-1) 個の b による自己初期化
--     * Word8 の log 篩 + しきい値スキャン
--     * large prime 1 個までの部分関係をペアリングして完全関係に昇格
--     * GF(2) 上のガウス消去（Integer をビットベクタとして使用）
module Factor.SIQS
  ( siqsFactor
  , siqsParams
  ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Monad (forM, forM_, when, unless)
import Data.Array (Array, listArray, (!))
import Data.Array.Base (unsafeRead, unsafeWrite)
import Data.Array.IO (IOUArray, newArray)
import Data.Array.Unsafe (unsafeFreeze)
import Data.Array.Unboxed (UArray, elems)
import qualified Data.Array.Unboxed as U
import Data.Bits (bit, testBit, xor, (.|.))
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortOn)
import qualified Data.Map.Strict as M
import Data.Word (Word8)
import GHC.Clock (getMonotonicTime)

import Factor.Arith
import Factor.Primes (isPrime, primesUpTo)
import Factor.Types (Deadline, Logger)

-- ---------------------------------------------------------------------------
-- パラメータ
-- ---------------------------------------------------------------------------

-- | 桁数 -> (因数基底の上限 B, 篩の片側幅 M)。
siqsParams :: Int -> (Int, Int)
siqsParams digits = pick table
  where
    table =
      [ (24,     1200,  15000)
      , (30,     2000,  20000)
      , (36,     3500,  25000)
      , (42,     6000,  30000)
      , (48,    10000,  40000)
      , (54,    18000,  55000)
      , (60,    30000,  65000)
      , (66,    50000,  80000)
      , (72,    85000, 110000)
      , (78,   140000, 140000)
      , (84,   220000, 180000)
      , (90,   350000, 220000)
      , (96,   520000, 260000)
      , (102,  750000, 300000)
      , (110, 1100000, 350000)
      ]
    pick [] = (1100000, 350000)
    pick ((d, b, m) : rest)
      | digits <= d = (b, m)
      | otherwise   = pick rest

-- | 篩から除外する小さい素数の上限（除外分はしきい値で補正する）。
minSievePrime :: Int
minSievePrime = 20

-- | しきい値の緩め具合（large prime 1 個分 + 小素数スキップ分）。
thresholdTolerance :: Double
thresholdTolerance = 1.8

-- | large prime の上限倍率。
largePrimeMult :: Integer
largePrimeMult = 128

-- ---------------------------------------------------------------------------
-- 因数基底
-- ---------------------------------------------------------------------------

data FBase = FBase
  { fbP     :: !(UArray Int Int)   -- ^ 素数
  , fbLg    :: !(UArray Int Int)   -- ^ round(log2 p)
  , fbT     :: !(UArray Int Int)   -- ^ sqrt(N) mod p
  , fbOk    :: !(UArray Int Bool)  -- ^ 根が使えるか（奇素数かつ p∤N）
  , fbCount :: !Int
  , fbLo    :: !Int                -- ^ 篩を開始するインデックス
  , fbMax   :: !Int                -- ^ 最大素数
  }

buildFBase :: Integer -> Int -> FBase
buildFBase bigN bBound = FBase
  { fbP     = listArrayU ps
  , fbLg    = listArrayU (map lg2 ps)
  , fbT     = listArrayU ts
  , fbOk    = listArrayB oks
  , fbCount = cnt
  , fbLo    = lo
  , fbMax   = if null ps then 2 else last ps
  }
  where
    entries = [ e | p <- elems (primesUpTo bBound), Just e <- [classify p] ]
    classify 2 = Just (2 :: Int, 1 :: Int, False)
    classify p
      | bigN `mod` pI == 0             = Just (p, 0, False)
      | jacobi (bigN `mod` pI) pI /= 1 = Nothing
      | otherwise = case sqrtMod (bigN `mod` pI) pI of
          Just t  -> Just (p, fromInteger t, True)
          Nothing -> Nothing
      where pI = toInteger p
    ps  = [ p | (p, _, _) <- entries ]
    ts  = [ t | (_, t, _) <- entries ]
    oks = [ o | (_, _, o) <- entries ]
    cnt = length ps
    lo  = length (takeWhile (< minSievePrime) ps)
    lg2 p = round (logBase 2 (fromIntegral p :: Double)) :: Int
    listArrayU xs = U.listArray (0, length xs - 1) xs :: UArray Int Int
    listArrayB xs = U.listArray (0, length xs - 1) xs :: UArray Int Bool

-- | Knuth-Schroeppel の乗数選択。
bestMultiplier :: Integer -> Int
bestMultiplier n = fst (foldl' better (1, -1 / 0) [ (k, score k) | k <- candidates ])
  where
    better acc@(_, s0) cur@(_, s) = if s > s0 then cur else acc
    candidates = [ k | k <- [1 .. 97], squareFree k ]
    squareFree k = all (\d -> k `mod` (d * d) /= 0) [2 .. 9]
    smallOdd = [ p | p <- elems (primesUpTo 1000), p > 2 ]
    score :: Int -> Double
    score k =
      let kn = n * toInteger k
          base = -0.5 * log (fromIntegral k :: Double)
          p2 = case kn `mod` 8 of
                 1 -> 2 * log 2
                 5 -> log 2
                 3 -> 0.5 * log 2
                 7 -> 0.5 * log 2
                 _ -> 0
          contrib p =
            let pI = toInteger p
                lp = log (fromIntegral p :: Double)
            in if kn `mod` pI == 0
                 then lp / fromIntegral p
                 else if jacobi (kn `mod` pI) pI == 1
                        then 2 * lp / fromIntegral (p - 1)
                        else 0
      in base + p2 + sum (map contrib smallOdd)

-- ---------------------------------------------------------------------------
-- 関係式
-- ---------------------------------------------------------------------------

-- | relX^2 ≡ (Π p_i^e_i) * relExtra^2  (mod bigN)
data Rel = Rel
  { relX     :: !Integer
  , relExp   :: !(IM.IntMap Int)   -- ^ キー -1 は符号（負なら 1）
  , relExtra :: !Integer
  }

relVec :: Rel -> Integer
relVec r = IM.foldlWithKey' step 0 (relExp r)
  where step acc i e = if odd e then acc .|. bit (i + 1) else acc

-- ---------------------------------------------------------------------------
-- 本体
-- ---------------------------------------------------------------------------

siqsFactor :: Int -> Logger -> Deadline -> Integer -> IO (Maybe Integer)
siqsFactor workers logg deadline n
  | n < 4      = return Nothing
  | even n     = return (Just 2)
  | isSquare n = return (Just (isqrt n))
  | isPrime n  = return Nothing
  | otherwise  = do
      let digits = length (show n)
          (bBound, mHalf) = siqsParams digits
          k = bestMultiplier n
          bigN = n * toInteger k
          fb = buildFBase bigN bBound
      if fbCount fb < 30
        then return Nothing
        else do
          logg $ "    [SIQS] " ++ show digits ++ "桁 / 乗数 k=" ++ show k
                 ++ " / 因数基底 " ++ show (fbCount fb) ++ " 個 (B=" ++ show bBound
                 ++ ") / 篩幅 M=" ++ show mHalf ++ " / " ++ show workers ++ " スレッド"
          runSIQS workers logg deadline n bigN fb mHalf

runSIQS :: Int -> Logger -> Deadline -> Integer -> Integer -> FBase -> Int
        -> IO (Maybe Integer)
runSIQS workers logg deadline n bigN fb mHalf = do
  lock    <- newMVar ()
  relsRef <- newIORef []
  cntRef  <- newIORef (0 :: Int)
  partRef <- newIORef (M.empty :: M.Map Integer Rel)
  stopRef <- newIORef False
  combRef <- newIORef (0 :: Int)
  t0 <- getMonotonicTime

  let target0 = fbCount fb + 32

      addFull r = do
        modifyIORef' relsRef (r :)
        modifyIORef' cntRef (+ 1)

      combine r1 r2 lp = Rel
        { relX     = relX r1 * relX r2 `mod` bigN
        , relExp   = IM.unionWith (+) (relExp r1) (relExp r2)
        , relExtra = relExtra r1 * relExtra r2 * lp `mod` bigN
        }

      -- ワーカーから呼ばれるので MVar で直列化する
      emit :: MVar () -> [Either (Integer, Rel) Rel] -> IO ()
      emit lk items = withMVar lk $ \_ -> forM_ items $ \item -> case item of
        Right r -> addFull r
        Left (lp, r) -> do
          m <- readIORef partRef
          case M.lookup lp m of
            Nothing -> writeIORef partRef (M.insert lp r m)
            Just r0 -> do
              modifyIORef' combRef (+ 1)
              addFull (combine r0 r lp)

      worker w = do
        let loop g = do
              stop <- readIORef stopRef
              now  <- getMonotonicTime
              unless (stop || now > deadline) $ do
                g' <- sievePolyGroup fb bigN mHalf stopRef deadline (emit lock) g
                loop g'
        loop (mkGen (0x5eed1234 + fromIntegral w * 7919))

      waitFor target =
        let go lastLog = do
              cnt <- readIORef cntRef
              now <- getMonotonicTime
              if cnt >= target then return True
                else if now > deadline then return False
                else do
                  lastLog' <-
                    if now - lastLog > 10
                      then do
                        nc <- readIORef combRef
                        logg $ "    [SIQS] 関係式 " ++ show cnt ++ "/" ++ show target
                               ++ " (large prime 合成 " ++ show nc ++ ") / 経過 "
                               ++ show (round (now - t0) :: Int) ++ "秒"
                        return now
                      else return lastLog
                  threadDelay 200000
                  go lastLog'
        in go t0

      round' target = do
        writeIORef stopRef False
        tids <- forM [0 .. workers - 1] (forkIO . worker)
        ok <- waitFor target
        writeIORef stopRef True
        mapM_ killThread tids
        if not ok
          then return Nothing
          else do
            rels <- readIORef relsRef
            logg $ "    [SIQS] 線形代数 (" ++ show (length rels)
                   ++ " 関係式 / GF(2) ガウス消去)"
            case solve n bigN fb (reverse rels) of
              Just f  -> return (Just f)
              Nothing -> do
                now <- getMonotonicTime
                if now > deadline
                  then return Nothing
                  else do
                    logg "    [SIQS] 従属関係から因数が出ず。関係式を追加収集します"
                    round' (target + 32)

  round' target0

-- ---------------------------------------------------------------------------
-- 多項式の生成と篩
-- ---------------------------------------------------------------------------

-- | a を 1 つ選び、その a に属する 2^(s-1) 個の多項式をすべて篩う。
sievePolyGroup :: FBase -> Integer -> Int -> IORef Bool -> Deadline
               -> ([Either (Integer, Rel) Rel] -> IO ()) -> Gen -> IO Gen
sievePolyGroup fb bigN mHalf stopRef deadline emit gen = do
  let (a, aIdx, gen') = chooseA fb bigN mHalf gen
      cnt = fbCount fb
      aInv = U.listArray (0, cnt - 1)
               [ if fbOk fb U.! i && a `mod` toInteger p /= 0
                   then invModInt (fromInteger (a `mod` toInteger p)) p
                   else 0
               | i <- [0 .. cnt - 1], let p = fbP fb U.! i
               ] :: UArray Int Int
      bls = [ blFor a (fbP fb U.! i) (fbT fb U.! i) | i <- aIdx ]
      s = length aIdx
      nPoly = bit (s - 1) :: Int
  forM_ [0 .. nPoly - 1] $ \pidx -> do
    stop <- readIORef stopRef
    now  <- getMonotonicTime
    unless (stop || now > deadline) $ do
      let b = signedSum pidx bls `mod` a
          c = (b * b - bigN) `div` a
      rels <- sieveOne fb bigN mHalf a b c aIdx aInv
      emit rels
  return gen'
  where
    signedSum pidx = go 0 (0 :: Int)
      where
        go acc _ [] = acc
        go acc j (x:xs)
          | j == 0             = go (acc + x) 1 xs
          | testBit pidx (j - 1) = go (acc - x) (j + 1) xs
          | otherwise          = go (acc + x) (j + 1) xs

    -- B_l = (a/q) * gamma,  gamma ≡ t * (a/q)^{-1} (mod q)
    blFor a q t =
      let aq = a `div` toInteger q
          aqm = fromInteger (aq `mod` toInteger q) :: Int
          gamma = (t * invModInt aqm q) `mod` q
          gamma' = if gamma > q `div` 2 then q - gamma else gamma
      in aq * toInteger gamma'

-- | a = q_1...q_s を選ぶ（積が sqrt(2N)/M に近くなるように）。
chooseA :: FBase -> Integer -> Int -> Gen -> (Integer, [Int], Gen)
chooseA fb bigN mHalf gen0
  | length sievable < 8 = (toInteger (fbP fb U.! last sievable), [last sievable], gen0)
  | otherwise =
      let (idxs, gen') = pickAll (s - 1) [] gen0 (0 :: Int)
          partial = product [ toInteger (fbP fb U.! i) | i <- idxs ]
          allIdx = case closestTo (target `div` max 1 partial) idxs of
                     Just j  -> sortOn (\i -> fbP fb U.! i) (j : idxs)
                     Nothing -> sortOn (\i -> fbP fb U.! i) idxs
      in (product [ toInteger (fbP fb U.! i) | i <- allIdx ], allIdx, gen')
  where
    target = max 2 (isqrt (2 * bigN) `div` toInteger (max 1 mHalf))
    sievable = [ i | i <- [fbLo fb .. fbCount fb - 1], fbOk fb U.! i ]
    pmax = fbMax fb

    -- 1 個あたりの素数サイズが FB に収まる最小の s
    s = min 14 (pickS 3)
    pickS j
      | j >= 14 = 14
      | iroot j target <= toInteger (max 2 (pmax `div` 2)) = j
      | otherwise = pickS (j + 1)

    vTarget = iroot s target
    inWindow lo hi = [ i | i <- sievable
                     , let p = toInteger (fbP fb U.! i), p >= lo, p <= hi ]
    window =
      let w1 = inWindow (vTarget `div` 2) (vTarget * 2)
          w2 = inWindow (vTarget `div` 4) (vTarget * 4)
          w3 = drop (length sievable `div` 2) sievable
      in if length w1 >= 3 * s then w1
         else if length w2 >= 3 * s then w2
         else if length w3 >= 3 * s then w3
         else sievable
    wArr = listArray (0, wLen - 1) window :: Array Int Int
    wLen = length window

    pickAll 0 acc g _ = (acc, g)
    pickAll k acc g tries
      | tries > 200 = (acc, g)          -- 念のための脱出口
      | otherwise =
          let (w, g') = nextWord g
              i = wArr ! fromIntegral (w `mod` fromIntegral (max 1 wLen))
          in if i `elem` acc
               then pickAll k acc g' (tries + 1)
               else pickAll (k - 1) (i : acc) g' (tries + 1)

    -- 目標値に最も近い（未使用の）FB 素数を選ぶ
    closestTo v used =
      case [ i | i <- sievable, i `notElem` used ] of
        []     -> Nothing
        (c0:cs) -> Just (fst (foldl' step (c0, key c0) cs))
      where
        key i = abs (toInteger (fbP fb U.! i) - v)
        step best@(_, bk) i = let k = key i in if k < bk then (i, k) else best

-- | 1 つの多項式 g(x) = a x^2 + 2 b x + c を篩い、関係式を集める。
sieveOne :: FBase -> Integer -> Int -> Integer -> Integer -> Integer
         -> [Int] -> UArray Int Int -> IO [Either (Integer, Rel) Rel]
sieveOne fb bigN mHalf a b c aIdx aInv = do
  let size = 2 * mHalf + 1
      cnt  = fbCount fb
  arr <- newArray (0, size - 1) 0 :: IO (IOUArray Int Word8)
  r1m <- newArray (0, cnt - 1) 0 :: IO (IOUArray Int Int)
  r2m <- newArray (0, cnt - 1) 0 :: IO (IOUArray Int Int)

  -- 根の計算（全 FB について）＋ 篩（fbLo 以上のみ）
  forM_ [0 .. cnt - 1] $ \i ->
    when (fbOk fb U.! i && aInv U.! i /= 0) $ do
      let p  = fbP fb U.! i
          t  = fbT fb U.! i
          ai = aInv U.! i
          bm = fromInteger (b `mod` toInteger p)
          r1 = (ai * ((t - bm) `mod` p)) `mod` p
          r2 = (ai * ((p - t - bm) `mod` p)) `mod` p
          lg = fromIntegral (fbLg fb U.! i) :: Word8
      unsafeWrite r1m i r1
      unsafeWrite r2m i r2
      when (i >= fbLo fb) $ do
        let sieveFrom !j
              | j >= size = return ()
              | otherwise = do
                  v <- unsafeRead arr j
                  unsafeWrite arr j (v + lg)
                  sieveFrom (j + p)
        sieveFrom ((r1 + mHalf) `mod` p)
        when (r2 /= r1) $ sieveFrom ((r2 + mHalf) `mod` p)

  r1s <- unsafeFreeze r1m :: IO (UArray Int Int)
  r2s <- unsafeFreeze r2m :: IO (UArray Int Int)

  -- しきい値スキャン
  let maxG = toInteger mHalf * isqrt (bigN `div` 2)
      thresh = fromIntegral (max 1 (bitLength maxG
                 - round (thresholdTolerance
                          * logBase 2 (fromIntegral (fbMax fb) :: Double))
                 - 6)) :: Word8
      scan !j acc
        | j >= size = return acc
        | otherwise = do
            v <- unsafeRead arr j
            if v >= thresh then scan (j + 1) (j : acc) else scan (j + 1) acc
  cands <- scan 0 []

  let lpBound = toInteger (fbMax fb) * largePrimeMult
      pmaxSq  = toInteger (fbMax fb) * toInteger (fbMax fb)
      aIdxSet = IM.fromList [ (i, 1 :: Int) | i <- aIdx ]

      examine j =
        let x  = j - mHalf
            xI = toInteger x
            gx = (a * xI + 2 * b) * xI + c
            sgn = if gx < 0 then IM.singleton (-1) 1 else IM.empty
        in if gx == 0 then Nothing else
             let go !i !acc !rest
                   | i >= cnt = (acc, rest)
                   | otherwise =
                       let p  = fbP fb U.! i
                           pI = toInteger p
                           usable = fbOk fb U.! i && aInv U.! i /= 0
                           hit = if usable
                                   then ((x - (r1s U.! i)) `mod` p == 0)
                                        || ((x - (r2s U.! i)) `mod` p == 0)
                                   else True
                       in if hit && rest `mod` pI == 0
                            then let (rest', e) = divOut rest pI 0
                                 in go (i + 1) (IM.insert i e acc) rest'
                            else go (i + 1) acc rest
                 (expMap0, rest0) = go 0 sgn (abs gx)
                 expMap = IM.unionWith (+) expMap0 aIdxSet
                 relx = (a * xI + b) `mod` bigN
             in if rest0 == 1
                  then Just (Right (Rel relx expMap 1))
                  else if rest0 > 1 && rest0 < min lpBound pmaxSq
                         then Just (Left (rest0, Rel relx expMap 1))
                         else Nothing

  return [ r | Just r <- map examine cands ]
  where
    divOut !v !p !e
      | v `mod` p == 0 = divOut (v `div` p) p (e + 1)
      | otherwise      = (v, e :: Int)

-- ---------------------------------------------------------------------------
-- 線形代数 (GF(2))
-- ---------------------------------------------------------------------------

solve :: Integer -> Integer -> FBase -> [Rel] -> Maybe Integer
solve n bigN fb rels = firstJust (map tryDep deps)
  where
    relArr = listArray (0, length rels - 1) rels :: Array Int Rel
    deps = dependencies (map relVec rels)

    tryDep idxs =
      let sel    = map (relArr !) idxs
          xprod  = foldl' (\acc r -> acc * relX r `mod` bigN) 1 sel
          expSum = foldl' (IM.unionWith (+)) IM.empty (map relExp sel)
          extra  = foldl' (\acc r -> acc * relExtra r `mod` bigN) 1 sel
          yprod  = IM.foldlWithKey' step extra expSum
          step acc i e
            | i < 0     = acc
            | otherwise = acc * powMod (toInteger (fbP fb U.! i))
                                       (toInteger (e `div` 2)) bigN `mod` bigN
      in if not (all even (IM.elems expSum))
           then Nothing
           else pick (gcd (xprod - yprod) n) (gcd (xprod + yprod) n)

    pick g1 g2
      | g1 > 1 && g1 < n = Just g1
      | g2 > 1 && g2 < n = Just g2
      | otherwise        = Nothing

    firstJust xs = case [ v | Just v <- xs ] of
      (v:_) -> Just v
      []    -> Nothing

-- | オンライン方式のガウス消去。0 ベクトルになった時点で従属関係が 1 つ得られる。
dependencies :: [Integer] -> [[Int]]
dependencies vecs = go IM.empty [] (zip [0 ..] vecs)
  where
    go _ acc [] = reverse acc
    go piv acc ((i, v) : rest) =
      let (v', h') = reduce piv v (bit i)
      in if v' == 0
           then go piv (indicesOf h' : acc) rest
           else go (IM.insert (bitLength v' - 1) (v', h') piv) acc rest
    reduce piv v h
      | v == 0    = (v, h)
      | otherwise = case IM.lookup (bitLength v - 1) piv of
          Just (pv, ph) -> reduce piv (v `xor` pv) (h `xor` ph)
          Nothing       -> (v, h)
    indicesOf h = [ i | i <- [0 .. bitLength h - 1], testBit h i ]
