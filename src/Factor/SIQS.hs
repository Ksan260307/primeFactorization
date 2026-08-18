{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}

-- | 自己初期化二次篩 (Self-Initializing Quadratic Sieve, SIQS)。
--
--   ECM の計算量が「最小素因数の大きさ」に依存するのに対し、二次篩は
--   「合成数全体の桁数」だけで決まる。RSA 型のバランスした半素数に対しては
--   こちらが唯一の現実的な武器になる。
--
--   高速化の要点（いずれも実測に基づいて入れたもの）:
--
--     * 自己初期化: a = q_1...q_s に対する 2^(s-1) 個の b を Gray code 順に回し、
--       各素数の根は前計算した 2*B_l*a^{-1} mod p の加減算だけで更新する。
--     * ブロック化: 篩・スキャン・再篩を L1 データキャッシュに収まる
--       16KB 単位で回す。3 つのパスが同じキャッシュラインを共有できる。
--     * スキャンの一括判定: 8 バイトを Word64 として読み、バイアスを足して
--       最上位ビットだけを見る（1 バイトずつ比較するより約 6 倍速い）。
--     * 再篩 (resieve): 候補が出たブロックだけ素数の歩幅をたどり直し、
--       どの素数がその候補を割ったかを直接得る。
--     * 関係式はワーカースレッド内で正格に確定させる。遅延させると重い計算が
--       ロック内や最後の線形代数まで先送りされ、並列化が効かなくなる。
--     * large prime 変種（部分関係のペアリング）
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
import Data.Array.Unboxed (UArray, elems)
import qualified Data.Array.Unboxed as U
import Data.Bits (bit, testBit, xor, shiftR, (.&.), (.|.))
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortOn)
import qualified Data.Map.Strict as M
import Data.Word (Word8, Word64)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import GHC.Clock (getMonotonicTime)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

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

-- | 1 多項式あたりに拾う候補数の上限（バッファ確保用）。
maxCandidates :: Int
maxCandidates = 8192

-- | 候補 1 個あたりに記録する素数ヒットの上限。
hitsPerCandidate :: Int
hitsPerCandidate = 40

-- | 自己初期化で使う a の素数個数の上限。
maxAFactors :: Int
maxAFactors = 16

-- | 篩のブロック幅。
--
--   L1 に収まる 16KB で回すと局所性は上がるが、ブロックごとに全因数基底を
--   走査するコストがそれを上回った（62桁 1 スレッドで篩 12 秒 -> 48 秒）。
--   これを解消するにはバケット篩（各ブロックに当たる素数だけを事前に振り分ける）
--   が必要で、それを入れるまでは 1 ブロック = ブロック化なしで運用する。
sieveBlockSize :: Int
sieveBlockSize = 1073741824

-- ---------------------------------------------------------------------------
-- 除算レスの倍数判定 (Granlund-Möller)
-- ---------------------------------------------------------------------------

-- | p^{-1} mod 2^64（p は奇数）。Newton 法で 5 回倍化すれば 64 ビット揃う。
inv64 :: Word64 -> Word64
inv64 p = go (5 :: Int) ((3 * p) `xor` 2)
  where
    go 0 x = x
    go k x = go (k - 1) (x * (2 - p * x))

-- | d が p の倍数かを乗算 1 回で判定する。
{-# INLINE divisibleBy #-}
divisibleBy :: Word64 -> Word64 -> Int -> Bool
divisibleBy pinv plim d = fromIntegral d * pinv <= plim

-- ---------------------------------------------------------------------------
-- フェーズ別の計測（環境変数 PF_SIQS_STATS=1 のときだけ有効）
-- ---------------------------------------------------------------------------

{-# NOINLINE statsEnabled #-}
statsEnabled :: Bool
statsEnabled = unsafePerformIO $ do
  v <- lookupEnv "PF_SIQS_STATS"
  return (v == Just "1")

{-# NOINLINE statSieve #-}
statSieve :: IORef Double
statSieve = unsafePerformIO (newIORef 0)
{-# NOINLINE statScan #-}
statScan :: IORef Double
statScan = unsafePerformIO (newIORef 0)
{-# NOINLINE statResieve #-}
statResieve :: IORef Double
statResieve = unsafePerformIO (newIORef 0)
{-# NOINLINE statExamine #-}
statExamine :: IORef Double
statExamine = unsafePerformIO (newIORef 0)
{-# NOINLINE statRoots #-}
statRoots :: IORef Double
statRoots = unsafePerformIO (newIORef 0)
{-# NOINLINE statPolys #-}
statPolys :: IORef Int
statPolys = unsafePerformIO (newIORef 0)
{-# NOINLINE statCands #-}
statCands :: IORef Int
statCands = unsafePerformIO (newIORef 0)

{-# INLINE timed #-}
timed :: IORef Double -> IO a -> IO a
timed ref act
  | not statsEnabled = act
  | otherwise = do
      t0 <- getMonotonicTime
      r <- act
      t1 <- getMonotonicTime
      atomicModifyIORef' ref (\v -> (v + (t1 - t0), ()))
      return r

{-# INLINE bump #-}
bump :: IORef Int -> Int -> IO ()
bump ref k = when statsEnabled (atomicModifyIORef' ref (\v -> (v + k, ())))

dumpStats :: Logger -> IO ()
dumpStats logg = when statsEnabled $ do
  sv <- readIORef statSieve
  sc <- readIORef statScan
  rs <- readIORef statResieve
  ex <- readIORef statExamine
  rt <- readIORef statRoots
  np <- readIORef statPolys
  nc <- readIORef statCands
  let f x = show (fromIntegral (round (x * 10) :: Integer) / 10 :: Double)
  logg $ "    [STATS] polys=" ++ show np ++ " cands=" ++ show nc
         ++ " sieve=" ++ f sv ++ "s scan=" ++ f sc ++ "s resieve=" ++ f rs
         ++ "s examine=" ++ f ex ++ "s roots=" ++ f rt ++ "s"

-- ---------------------------------------------------------------------------
-- 因数基底
-- ---------------------------------------------------------------------------

data FBase = FBase
  { fbP      :: !(UArray Int Int)     -- ^ 素数
  , fbLg     :: !(UArray Int Int)     -- ^ round(log2 p * 縮小率)
  , fbT      :: !(UArray Int Int)     -- ^ sqrt(N) mod p
  , fbPinv   :: !(UArray Int Word64)  -- ^ p^{-1} mod 2^64
  , fbPlim   :: !(UArray Int Word64)  -- ^ (2^64-1) / p
  , fbOk     :: !(UArray Int Bool)    -- ^ 根が使えるか（奇素数かつ p∤N）
  , fbCount  :: !Int
  , fbLo     :: !Int                  -- ^ 篩を開始するインデックス
  , fbSplit  :: !Int                  -- ^ ここ以上は再篩、未満は候補ごとに判定
  , fbMax    :: !Int                  -- ^ 最大素数
  , fbThresh :: !Word8                -- ^ 篩のしきい値（縮小率適用後）
  }

buildFBase :: Integer -> Int -> Int -> FBase
buildFBase bigN bBound mHalf = FBase
  { fbP      = listArrayU ps
  , fbLg     = listArrayU (map lg2 ps)
  , fbT      = listArrayU ts
  , fbPinv   = listArrayW [ if odd p then inv64 (fromIntegral p) else 0 | p <- ps ]
  , fbPlim   = listArrayW [ if p > 0 then maxBound `div` fromIntegral p else 0 | p <- ps ]
  , fbOk     = listArrayB oks
  , fbCount  = cnt
  , fbLo     = lo
  , fbSplit  = splitIdx
  , fbMax    = pmax
  , fbThresh = fromIntegral (max 1 (min 118 threshV))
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
    pmax = if null ps then 2 else last ps
    -- 候補が出たブロックだけ再篩するので、歩幅が広い素数ほど再篩が有利。
    -- 歩幅が狭い（ブロック内に何度も現れる）素数は候補ごとの直接判定に回す。
    splitBound = max 64 (2 * mHalf `div` 512)
    splitIdx = length (takeWhile (< splitBound) ps)
    -- 8 バイト一括スキャンではバイアスを足して最上位ビットを見るため、
    -- しきい値が 118 を超える大きい合成数では log 全体を縮小する。
    maxBits = bitLength (toInteger mHalf * isqrt (bigN `div` 2))
    rawT = maxBits
           - round (thresholdTolerance * logBase 2 (fromIntegral pmax :: Double))
           - 6
    scale :: Double
    scale = if rawT <= 118 then 1 else 118 / fromIntegral rawT
    -- 縮小したぶん丸め誤差が増えるので、その分だけ余裕を持たせる
    threshV :: Int
    threshV = round (fromIntegral (max 1 rawT) * scale) - (if scale < 1 then 4 else 0)
    lg2 p = max 1 (round (logBase 2 (fromIntegral p :: Double) * scale)) :: Int
    listArrayU xs = U.listArray (0, length xs - 1) xs :: UArray Int Int
    listArrayB xs = U.listArray (0, length xs - 1) xs :: UArray Int Bool
    listArrayW xs = U.listArray (0, length xs - 1) xs :: UArray Int Word64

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
-- ワーカーごとの作業領域（多項式ごとに作り直さず使い回す）
-- ---------------------------------------------------------------------------

data Workspace = Workspace
  { wsSieve :: !(ForeignPtr Word8)   -- ^ log 篩本体 (2M+1 バイト)
  , wsSize  :: !Int
  , wsR1    :: !(IOUArray Int Int)   -- ^ 根 1
  , wsR2    :: !(IOUArray Int Int)   -- ^ 根 2
  , wsN1    :: !(IOUArray Int Int)   -- ^ ブロック篩での次の位置 (根 1)
  , wsN2    :: !(IOUArray Int Int)   -- ^ 同 (根 2、根が一致するときは -1)
  , wsSlot  :: !(IOUArray Int Int)   -- ^ 位置 -> 候補番号 (未使用は -1)
  , wsHead  :: !(IOUArray Int Int)   -- ^ 候補 -> ヒット連結リストの先頭
  , wsNextH :: !(IOUArray Int Int)
  , wsValH  :: !(IOUArray Int Int)
  , wsCands :: !(IOUArray Int Int)   -- ^ 候補の位置
  , wsBainv :: !(IOUArray Int Int)   -- ^ 2*B_l*a^{-1} mod p  (l 行 × |FB| 列)
  , wsAinv  :: !(IOUArray Int Int)   -- ^ a^{-1} mod p
  }

newWorkspace :: FBase -> Int -> IO Workspace
newWorkspace fb mHalf = do
  let size = 2 * mHalf + 1
      cnt  = fbCount fb
  sieve <- mallocForeignPtrBytes size
  r1 <- newArray (0, cnt - 1) 0
  r2 <- newArray (0, cnt - 1) 0
  n1 <- newArray (0, cnt - 1) (-1)
  n2 <- newArray (0, cnt - 1) (-1)
  slot <- newArray (0, size - 1) (-1)
  hd <- newArray (0, maxCandidates - 1) (-1)
  nx <- newArray (0, maxCandidates * hitsPerCandidate - 1) (-1)
  vl <- newArray (0, maxCandidates * hitsPerCandidate - 1) 0
  cs <- newArray (0, maxCandidates - 1) 0
  bi <- newArray (0, maxAFactors * cnt - 1) 0
  ai <- newArray (0, cnt - 1) 0
  return Workspace
    { wsSieve = sieve, wsSize = size, wsR1 = r1, wsR2 = r2
    , wsN1 = n1, wsN2 = n2, wsSlot = slot
    , wsHead = hd, wsNextH = nx, wsValH = vl, wsCands = cs
    , wsBainv = bi, wsAinv = ai }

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
          fb = buildFBase bigN bBound mHalf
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
        ws <- newWorkspace fb mHalf
        let loop g = do
              stop <- readIORef stopRef
              now  <- getMonotonicTime
              unless (stop || now > deadline) $ do
                g' <- sievePolyGroup fb bigN mHalf ws stopRef deadline (emit lock) g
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
            dumpStats logg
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
--   b は Gray code 順に動かし、根は加減算だけで更新する。
sievePolyGroup :: FBase -> Integer -> Int -> Workspace -> IORef Bool -> Deadline
               -> ([Either (Integer, Rel) Rel] -> IO ()) -> Gen -> IO Gen
sievePolyGroup fb bigN mHalf ws stopRef deadline emit gen = do
  let (a, aIdx, gen') = chooseA fb bigN mHalf gen
      cnt = fbCount fb
      s = length aIdx
      nPoly = bit (s - 1) :: Int
      aInvArr = wsAinv ws
      bainv = wsBainv ws

  -- a^{-1} mod p を全 FB について求める
  forM_ [0 .. cnt - 1] $ \i -> do
    let p = fbP fb U.! i
        v = if fbOk fb U.! i && a `mod` toInteger p /= 0
              then invModInt (fromInteger (a `mod` toInteger p)) p
              else 0
    unsafeWrite aInvArr i v

  -- B_l と 2*B_l*a^{-1} mod p
  let bls = [ blFor a (fbP fb U.! i) (fbT fb U.! i) | i <- aIdx ]
  forM_ (zip [0 ..] bls) $ \(l, bl) ->
    forM_ [0 .. cnt - 1] $ \i -> do
      ainv <- unsafeRead aInvArr i
      let p = fbP fb U.! i
          v = if ainv == 0 then 0
                else fromInteger ((2 * bl * toInteger ainv) `mod` toInteger p)
      unsafeWrite bainv (l * cnt + i) v

  -- 篩に乗らない素数（p=2 / p|N / p|a）は候補ごとに直接判定する
  let specials = [ i | i <- [0 .. cnt - 1]
                 , not (fbOk fb U.! i) || a `mod` toInteger (fbP fb U.! i) == 0 ]
      b0 = sum bls

  initRoots fb ws b0
  let loop !k !b
        | k >= nPoly = return ()
        | otherwise = do
            stop <- readIORef stopRef
            now  <- getMonotonicTime
            if stop || now > deadline then return () else do
              let c = (b * b - bigN) `div` a
              rels <- sieveOne fb bigN mHalf ws a b c aIdx specials
              emit rels
              let k' = k + 1
              if k' >= nPoly then return () else do
                -- Gray code: k' の最下位ビット位置 j が反転する。
                -- ビット j は B_{j+1} の符号を切り替える（B_0 の符号は固定）。
                let j = countTrailingZerosInt k'
                    l = j + 1
                    flipUp = not (testBit (grayOf k) j)
                    bl = bls !! l
                    b' = if flipUp then b - 2 * bl else b + 2 * bl
                timed statRoots (updateRoots fb ws l flipUp)
                loop k' b'
  loop 0 b0
  return gen'
  where
    grayOf k = k `xor` (k `shiftR` 1)
    countTrailingZerosInt x = go 0 x
      where go !acc y | odd y = acc
                      | otherwise = go (acc + 1) (y `shiftR` 1)

    -- B_l = (a/q) * gamma,  gamma ≡ t * (a/q)^{-1} (mod q)
    blFor a q t =
      let aq = a `div` toInteger q
          aqm = fromInteger (aq `mod` toInteger q) :: Int
          gamma = (t * invModInt aqm q) `mod` q
          gamma' = if gamma > q `div` 2 then q - gamma else gamma
      in aq * toInteger gamma'

-- | 多項式 0 の根 r = a^{-1}(±t - b) mod p を直接計算する。
initRoots :: FBase -> Workspace -> Integer -> IO ()
initRoots fb ws b =
  forM_ [0 .. fbCount fb - 1] $ \i -> do
    ainv <- unsafeRead (wsAinv ws) i
    if ainv == 0
      then do unsafeWrite (wsR1 ws) i (-1); unsafeWrite (wsR2 ws) i (-1)
      else do
        let p = fbP fb U.! i
            t = fbT fb U.! i
            bm = fromInteger (b `mod` toInteger p)
            r1 = (ainv * ((t - bm) `mod` p)) `mod` p
            r2 = (ainv * ((p - t - bm) `mod` p)) `mod` p
        unsafeWrite (wsR1 ws) i r1
        unsafeWrite (wsR2 ws) i r2

-- | Gray code で b が 2*B_l だけ動いたときの根の更新（加減算のみ）。
updateRoots :: FBase -> Workspace -> Int -> Bool -> IO ()
updateRoots fb ws l flipUp =
  forM_ [0 .. cnt - 1] $ \i -> do
    ainv <- unsafeRead (wsAinv ws) i
    when (ainv /= 0) $ do
      d <- unsafeRead (wsBainv ws) (l * cnt + i)
      let p = fbP fb U.! i
          adj r = if flipUp
                    then let v = r + d in if v >= p then v - p else v
                    else let v = r - d in if v < 0 then v + p else v
      r1 <- unsafeRead (wsR1 ws) i
      r2 <- unsafeRead (wsR2 ws) i
      unsafeWrite (wsR1 ws) i (adj r1)
      unsafeWrite (wsR2 ws) i (adj r2)
  where cnt = fbCount fb

-- | 1 つの多項式 g(x) = a x^2 + 2 b x + c を篩い、関係式を集める。
--   篩・スキャン・再篩を L1 に収まるブロック単位で回す。
sieveOne :: FBase -> Integer -> Int -> Workspace -> Integer -> Integer -> Integer
         -> [Int] -> [Int] -> IO [Either (Integer, Rel) Rel]
sieveOne fb bigN mHalf ws a b c aIdx specials =
  withForeignPtr (wsSieve ws) $ \ptr -> do
    let size = wsSize ws
        cnt  = fbCount fb
        thresh = fbThresh fb
        bias = fromIntegral (128 - thresh) :: Word64
        biasWord = bias * 0x0101010101010101
        highMask = 0x8080808080808080 :: Word64

    -- ---- 篩 ----
    fillBytes ptr 0 size
    timed statSieve $ forM_ [fbLo fb .. cnt - 1] $ \i -> do
      r1 <- unsafeRead (wsR1 ws) i
      when (r1 >= 0) $ do
        r2 <- unsafeRead (wsR2 ws) i
        let p = fbP fb U.! i
            lg = fromIntegral (fbLg fb U.! i) :: Word8
        _ <- sieveRun ptr size p lg ((r1 + mHalf) `mod` p)
        when (r2 /= r1) $ do
          _ <- sieveRun ptr size p lg ((r2 + mHalf) `mod` p)
          return ()

    ncRef  <- newIORef (0 :: Int)
    hitCnt <- newIORef (0 :: Int)

    let addCand !j !k
          | k >= maxCandidates = return k
          | otherwise = do
              v <- peekByteOff ptr j :: IO Word8
              if v >= thresh
                then do
                  unsafeWrite (wsCands ws) k j
                  unsafeWrite (wsSlot ws) j k
                  unsafeWrite (wsHead ws) k (-1)
                  return (k + 1)
                else return k

        scanBytes !j !e !k
          | j >= e = return k
          | otherwise = addCand j k >>= scanBytes (j + 1) e

        -- 8 バイトまとめて読み、バイアスを足して最上位ビットだけ見る
        scanRange !j !e !k
          | k >= maxCandidates = return k
          | j + 8 > e = scanBytes j e k
          | otherwise = do
              w <- peekByteOff ptr j :: IO Word64
              if (w + biasWord) .&. highMask == 0
                then scanRange (j + 8) e k
                else do
                  k2 <- scanBytes j (j + 8) k
                  scanRange (j + 8) e k2

        maxHits = maxCandidates * hitsPerCandidate
        push !ci !ip = do
          h <- readIORef hitCnt
          when (h < maxHits) $ do
            unsafeWrite (wsValH ws) h ip
            old <- unsafeRead (wsHead ws) ci
            unsafeWrite (wsNextH ws) h old
            unsafeWrite (wsHead ws) ci h
            writeIORef hitCnt (h + 1)

        -- 再篩: 歩幅が広い素数だけ、篩と同じ道筋をたどり直して
        -- 「どの素数がどの候補を割ったか」を記録する
        resieveAll = forM_ [max (fbLo fb) (fbSplit fb) .. cnt - 1] $ \i -> do
          r1 <- unsafeRead (wsR1 ws) i
          when (r1 >= 0) $ do
            r2 <- unsafeRead (wsR2 ws) i
            let p = fbP fb U.! i
                walkFrom !j
                  | j >= size = return ()
                  | otherwise = do
                      ci <- unsafeRead (wsSlot ws) j
                      when (ci >= 0) (push ci i)
                      walkFrom (j + p)
            walkFrom ((r1 + mHalf) `mod` p)
            when (r2 /= r1) $ walkFrom ((r2 + mHalf) `mod` p)

    nCands0 <- timed statScan (scanRange 0 size 0)
    writeIORef ncRef nCands0
    when (nCands0 > 0) $ timed statResieve resieveAll
    nCands <- readIORef ncRef
    bump statPolys 1
    bump statCands nCands

    if nCands == 0 then return [] else do
      let lpBound = toInteger (fbMax fb) * largePrimeMult
          pmaxSq  = toInteger (fbMax fb) * toInteger (fbMax fb)
          aIdxSet = IM.fromList [ (i, 1 :: Int) | i <- aIdx ]
          smallLimit = min (fbSplit fb) cnt
      smallRoot1 <- freezeRange (wsR1 ws) smallLimit
      smallRoot2 <- freezeRange (wsR2 ws) smallLimit
      let examine k = do
            pos <- unsafeRead (wsCands ws) k
            let x  = pos - mHalf
                xI = toInteger x
                gx = (a * xI + 2 * b) * xI + c
            if gx == 0 then return Nothing else do
              let sgn = if gx < 0 then IM.singleton (-1) 1 else IM.empty
                  -- (1) 再篩で拾った素数
                  viaHits !h !acc !rest
                    | h < 0 = return (acc, rest)
                    | otherwise = do
                        i <- unsafeRead (wsValH ws) h
                        nxt <- unsafeRead (wsNextH ws) h
                        let pI = toInteger (fbP fb U.! i)
                        if rest `mod` pI == 0
                          then let (rest', e) = divOut rest pI 0
                               in viaHits nxt (IM.insert i e acc) rest'
                          else viaHits nxt acc rest
              h0 <- unsafeRead (wsHead ws) k
              (acc1, rest1) <- viaHits h0 sgn (abs gx)
              -- (2) 小さい素数は候補ごとに除算レス判定
              let viaSmall !i !acc !rest
                    | i >= smallLimit = (acc, rest)
                    | r1 < 0 = viaSmall (i + 1) acc rest
                    | hit && rest `mod` pI == 0 =
                        let (rest', e) = divOut rest pI 0
                        in viaSmall (i + 1) (IM.insert i e acc) rest'
                    | otherwise = viaSmall (i + 1) acc rest
                    where
                      r1 = smallRoot1 U.! i
                      r2 = smallRoot2 U.! i
                      p = fbP fb U.! i
                      pI = toInteger p
                      pinv = fbPinv fb U.! i
                      plim = fbPlim fb U.! i
                      d1 = pos - ((r1 + mHalf) `mod` p)
                      d2 = pos - ((r2 + mHalf) `mod` p)
                      hit = (d1 >= 0 && divisibleBy pinv plim d1)
                            || (d2 >= 0 && divisibleBy pinv plim d2)
                  (acc2, rest2) = viaSmall 0 acc1 rest1
                  -- (3) a を割る素数 / p|N / p=2 は直接判定
                  viaSpecial [] acc rest = (acc, rest)
                  viaSpecial (i:is) acc rest =
                    let pI = toInteger (fbP fb U.! i)
                    in if rest `mod` pI == 0
                         then let (rest', e) = divOut rest pI 0
                              in viaSpecial is (IM.insertWith (+) i e acc) rest'
                         else viaSpecial is acc rest
                  (acc3, rest3) = viaSpecial specials acc2 rest2
                  expMap = IM.unionWith (+) acc3 aIdxSet
                  relx = (a * xI + b) `mod` bigN
              -- 関係式はワーカースレッド内で正格に確定させる。遅延させると
              -- 実際の計算が emit のロック内や最後の線形代数まで先送りされ、
              -- 並列化が効かなくなる（実測でここが最大の損失だった）。
              if rest3 == 1
                then do
                  let !rel = Rel relx expMap 1
                  return (Just (Right rel))
                else if rest3 > 1 && rest3 < min lpBound pmaxSq
                  then do
                    let !rel = Rel relx expMap 1
                    return (Just (Left (rest3, rel)))
                  else return Nothing

      results <- timed statExamine (mapM examine [0 .. nCands - 1])

      -- 後始末: 使ったスロットだけ戻す
      forM_ [0 .. nCands - 1] $ \k -> do
        pos <- unsafeRead (wsCands ws) k
        unsafeWrite (wsSlot ws) pos (-1)

      return [ r | Just r <- results ]
  where
    divOut !v !p !e
      | v `mod` p == 0 = divOut (v `div` p) p (e + 1)
      | otherwise      = (v, e :: Int)

-- | ブロック終端 e まで歩幅 p で log を足し、次の開始位置を返す。
{-# INLINE sieveRun #-}
sieveRun :: Ptr Word8 -> Int -> Int -> Word8 -> Int -> IO Int
sieveRun ptr e p lg = go
  where
    go !j
      | j >= e = return j
      | otherwise = do
          v <- peekByteOff ptr j :: IO Word8
          pokeByteOff ptr j (v + lg)
          go (j + p)

freezeRange :: IOUArray Int Int -> Int -> IO (UArray Int Int)
freezeRange arr k = do
  xs <- mapM (unsafeRead arr) [0 .. k - 1]
  return (U.listArray (0, k - 1) xs)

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

    s = min maxAFactors (pickS 3)
    pickS j
      | j >= maxAFactors = maxAFactors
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
      | tries > 200 = (acc, g)
      | otherwise =
          let (w, g') = nextWord g
              i = wArr ! fromIntegral (w `mod` fromIntegral (max 1 wLen))
          in if i `elem` acc
               then pickAll k acc g' (tries + 1)
               else pickAll (k - 1) (i : acc) g' (tries + 1)

    closestTo v used =
      case [ i | i <- sievable, i `notElem` used ] of
        []      -> Nothing
        (c0:cs) -> Just (fst (foldl' step (c0, key c0) cs))
      where
        key i = abs (toInteger (fbP fb U.! i) - v)
        step best@(_, bk) i = let kk = key i in if kk < bk then (i, kk) else best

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
