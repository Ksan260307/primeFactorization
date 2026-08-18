{-# LANGUAGE BangPatterns #-}

-- | 全機能を対象にした回帰テスト。
--
--   外部テストフレームワークには依存せず、自前の軽量ハーネスで
--   1000 件規模のアサーションを実行する。各セクションは対応する
--   モジュールの公開 API を一通り踏むように構成している。
module Main (main) where

import Control.Monad (forM_, when, unless)
import Data.Bits (shiftR)
import Data.IORef
import Data.List (sort)
import qualified Data.Array.Unboxed as U
import GHC.Clock (getMonotonicTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO

import Factor.Arith
import Factor.Classic
import Factor.ECM
import Factor.Engine
import Factor.JSON
import Factor.Parse
import Factor.PMinus1
import Factor.Primes
import Factor.Report
import Factor.SIQS
import Factor.Types

-- ---------------------------------------------------------------------------
-- 軽量テストハーネス
-- ---------------------------------------------------------------------------

data Stats = Stats
  { stTotal  :: !Int
  , stFailed :: !Int
  , stMsgs   :: [String]
  , stGroup  :: String
  }

type T = IORef Stats

newT :: IO T
newT = newIORef (Stats 0 0 [] "")

group :: T -> String -> IO () -> IO ()
group t name body = do
  modifyIORef' t (\s -> s { stGroup = name })
  before <- readIORef t
  t0 <- getMonotonicTime
  body
  t1 <- getMonotonicTime
  after <- readIORef t
  let n = stTotal after - stTotal before
      f = stFailed after - stFailed before
  putStrLn $ "  " ++ pad 22 name ++ " " ++ pad 6 (show n) ++ " 件"
             ++ (if f == 0 then "  OK" else "  失敗 " ++ show f)
             ++ "   (" ++ showSecs (t1 - t0) ++ ")"
  where pad k s = s ++ replicate (max 0 (k - length s)) ' '

check :: T -> String -> Bool -> IO ()
check t label ok = modifyIORef' t $ \s -> s
  { stTotal = stTotal s + 1
  , stFailed = stFailed s + (if ok then 0 else 1)
  , stMsgs = if ok || length (stMsgs s) > 40
               then stMsgs s
               else stMsgs s ++ ["[" ++ stGroup s ++ "] " ++ label]
  }

checkEq :: (Eq a, Show a) => T -> String -> a -> a -> IO ()
checkEq t label expected actual =
  check t (label ++ ": expected " ++ show expected ++ " but got " ++ show actual)
          (expected == actual)

showSecs :: Double -> String
showSecs x = show (fromIntegral (round (x * 100) :: Integer) / 100 :: Double) ++ "s"

-- ---------------------------------------------------------------------------
-- 参照実装（テスト用の素朴な実装）
-- ---------------------------------------------------------------------------

refPowMod :: Integer -> Integer -> Integer -> Integer
refPowMod b e m = go (b `mod` m) e 1
  where
    go _ 0 acc = acc
    go x k acc = go (x * x `mod` m) (k `div` 2) (if odd k then acc * x `mod` m else acc)

refIsPrime :: Integer -> Bool
refIsPrime n
  | n < 2 = False
  | otherwise = all (\d -> n `mod` d /= 0) (takeWhile (\d -> d * d <= n) (2 : [3,5 ..]))

refFactor :: Integer -> [Integer]
refFactor = go (2 : [3,5 ..])
  where
    go _ 1 = []
    go ds@(d:rest) n
      | d * d > n      = [n]
      | n `mod` d == 0 = d : go ds (n `div` d)
      | otherwise      = go rest n
    go [] n = [n]

refBitLength :: Integer -> Int
refBitLength = go 0 . abs
  where
    go acc 0 = acc
    go acc n = go (acc + 1) (n `shiftR` 1)

-- | Jacobi 記号の定義どおりの計算（素因数分解経由）。
refJacobi :: Integer -> Integer -> Int
refJacobi a n = product [ legendre (a `mod` p) p | p <- refFactor n ]
  where
    legendre x p
      | x `mod` p == 0 = 0
      | refPowMod x ((p - 1) `div` 2) p == 1 = 1
      | otherwise = -1

-- 決定的な擬似乱数列（テストの再現性のため）
randStream :: Word -> [Integer]
randStream seed = go (mkGen (fromIntegral seed))
  where go g = let (w, g') = nextWord g in toInteger w : go g'

-- ---------------------------------------------------------------------------
-- 1. Factor.Arith
-- ---------------------------------------------------------------------------

testArith :: T -> IO ()
testArith t = do
  -- bitLength
  forM_ ([0 .. 40] ++ [2 ^ k | k <- [8, 16 .. 128 :: Int]]) $ \n ->
    checkEq t ("bitLength " ++ show n) (refBitLength n) (bitLength n)

  -- isqrt / isSquare
  forM_ ([0 .. 30] ++ take 20 (zipWith (*) (randStream 1) (randStream 8))) $ \n -> do
    let r = isqrt n
    check t ("isqrt " ++ show n) (r * r <= n && (r + 1) * (r + 1) > n)
  forM_ [0 .. 25] $ \k -> do
    check t ("isSquare " ++ show (k * k)) (isSquare (k * k))
    when (k > 0) $ check t ("not isSquare " ++ show (k * k + 1)) (not (isSquare (k * k + 1)))

  -- iroot / exactRoot
  forM_ [2 .. 5] $ \k -> forM_ [2 .. 8] $ \b -> do
    checkEq t ("exactRoot " ++ show k ++ " " ++ show b) (Just b) (exactRoot k (b ^ k))
    checkEq t ("exactRoot miss " ++ show k) Nothing (exactRoot k (b ^ k + 1))
  forM_ [1 .. 15] $ \n -> do
    let r = iroot 3 n
    check t ("iroot3 " ++ show n) (r ^ (3 :: Int) <= n && (r + 1) ^ (3 :: Int) > n)

  -- perfectPower
  checkEq t "perfectPower 1024" (Just (32, 2)) (perfectPower 1024)
  checkEq t "perfectPower 27" (Just (3, 3)) (perfectPower 27)
  checkEq t "perfectPower 2^101" (Just (2, 101)) (perfectPower (2 ^ (101 :: Int)))
  checkEq t "perfectPower 12 は冪でない" Nothing (perfectPower 12)
  check t "perfectPower は復元できる"
        (case perfectPower (7 ^ (6 :: Int)) of
           Just (b, e) -> b ^ e == 7 ^ (6 :: Int)
           Nothing -> False)
  forM_ [2 .. 20] $ \b -> check t ("perfectPower square " ++ show b)
    (case perfectPower (b * b) of Just (_, e) -> e >= 2; Nothing -> False)
  forM_ [2, 3, 5, 7, 11, 13, 17, 19, 23] $ \p ->
    checkEq t ("perfectPower prime " ++ show p) Nothing (perfectPower p)

  -- powMod / invMod
  let trips = take 40 (zip3 (randStream 2) (randStream 3) (map ((+ 3) . (`mod` 10007)) (randStream 4)))
  forM_ trips $ \(b, e, m) -> do
    let b' = b `mod` m
        e' = e `mod` 5000
    checkEq t ("powMod " ++ show (b', e', m)) (refPowMod b' e' m) (powMod b' e' m)
  forM_ (take 25 (map ((+ 2) . (`mod` 100003)) (randStream 5))) $ \a -> do
    let m = 100003 :: Integer
    case invMod a m of
      Just ai -> checkEq t ("invMod " ++ show a) 1 (a * ai `mod` m)
      Nothing -> check t ("invMod exists " ++ show a) (a `mod` m == 0)
  forM_ [3, 5, 7, 11, 13] $ \m -> forM_ [1 .. m - 1] $ \a ->
    checkEq t ("invModInt " ++ show (a, m)) 1
      ((a * toInteger (invModInt (fromInteger a) (fromInteger m))) `mod` m)

  -- jacobi
  forM_ [3, 5 .. 19] $ \n -> forM_ [0 .. n - 1] $ \a ->
    checkEq t ("jacobi " ++ show (a, n)) (refJacobi a n) (jacobi a n)

  -- sqrtMod
  forM_ [3, 5, 7, 11, 13, 17, 19, 23, 29] $ \p ->
    forM_ [1 .. p - 1] $ \a ->
      case sqrtMod a p of
        Just r  -> checkEq t ("sqrtMod " ++ show (a, p)) (a `mod` p) (r * r `mod` p)
        Nothing -> check t ("sqrtMod none " ++ show (a, p)) (jacobi a p == -1)

  -- 乱数の範囲
  forM_ (take 15 (zip (randStream 6) (randStream 7))) $ \(s, _) -> do
    let (v, _) = randomR (10, 20) (mkGen (fromInteger (abs s `mod` 100000)))
    check t "randomR range" (v >= 10 && v <= 20)

-- ---------------------------------------------------------------------------
-- 2. Factor.Primes
-- ---------------------------------------------------------------------------

testPrimes :: T -> IO ()
testPrimes t = do
  -- 小さい数を全数チェック
  forM_ [0 .. 300] $ \n ->
    checkEq t ("isPrime " ++ show n) (refIsPrime n) (isPrime n)

  -- 篩の性質
  checkEq t "primesUpTo 10 の個数" 4 (length (U.elems (primesUpTo 10)))
  checkEq t "primesUpTo 100 の個数" 25 (length (U.elems (primesUpTo 100)))
  checkEq t "primesUpTo 1000 の個数" 168 (length (U.elems (primesUpTo 1000)))
  checkEq t "primesUpTo 10^5 の個数" 9592 (length (U.elems (primesUpTo 100000)))
  checkEq t "smallPrimes の個数" 78498 (length smallPrimesList)
  checkEq t "smallPrimeLimit" 1000000 smallPrimeLimit
  checkEq t "primesUpTo 1 は空" 0 (length (U.elems (primesUpTo 1)))
  checkEq t "primesInRange (100,200]" [101,103,107,109,113,127,131,137,139,149
                                      ,151,157,163,167,173,179,181,191,193,197,199]
          (U.elems (primesInRange 100 200))
  checkEq t "primesInRange 空" [] (U.elems (primesInRange 200 100))
  checkEq t "primesInRange 大区間の個数" 3636 (length (U.elems (primesInRange 1000000 1050000)))
  checkEq t "primesInRange は primesUpTo と一致"
          (U.elems (primesUpTo 100000)) (U.elems (primesInRange 1 100000))
  checkEq t "primesInRange 分割しても一致"
          (U.elems (primesUpTo 50000))
          (U.elems (primesInRange 1 20000) ++ U.elems (primesInRange 20000 50000))
  forM_ (U.elems (primesInRange 1000000 1000500)) $ \p ->
    check t ("primesInRange 素数性 " ++ show p) (isPrime (toInteger p))

  -- Carmichael 数（フェルマーテストを騙すが素数ではない）
  let carmichaels = [561, 1105, 1729, 2465, 2821, 6601, 8911, 10585, 15841
                    ,29341, 41041, 46657, 52633, 62745, 63973, 75361, 101101
                    ,115921, 126217, 162401, 172081, 188461, 252601, 278545]
  forM_ carmichaels $ \c ->
    check t ("Carmichael " ++ show c ++ " は合成数") (not (isPrime c))

  -- 強擬素数（底 2）
  forM_ [2047, 3277, 4033, 4681, 8321, 15841, 29341, 42799, 49141, 52633
        ,65281, 74665, 80581, 85489, 88357, 90751] $ \n ->
    check t ("底2の強擬素数 " ++ show n ++ " は合成数") (not (isPrime n))

  -- Mersenne 素数と大きい素数
  forM_ [2, 3, 5, 7, 13, 17, 19, 31, 61, 89, 107, 127, 521, 607] $ \e ->
    check t ("Mersenne 2^" ++ show e ++ "-1 は素数") (isPrime (2 ^ (e :: Int) - 1))
  forM_ [4, 6, 8, 9, 10, 11, 12, 14, 15, 16, 18, 20, 21, 22] $ \e ->
    check t ("Mersenne 2^" ++ show e ++ "-1 は合成数") (not (isPrime (2 ^ (e :: Int) - 1)))

  -- 既知の大きい素数 / 合成数
  let bigPrimes = [ 1000000007, 1000000009, 2147483647
                  , 67280421310721, 170141183460469231731687303715884105727
                  , 20988936657440586486151264256610222593863921
                  , 10000000000000000000000000000000000000121 ]
  forM_ bigPrimes $ \p -> check t ("大きい素数 " ++ show p) (isPrime p)
  let bigComposites = [ 4294967297, 18446744073709551617
                      , 2 ^ (67 :: Int) - 1, 10 ^ (30 :: Int) + 1
                      , 3825123056546413051, 318665857834031151167461 ]
  forM_ bigComposites $ \c -> check t ("大きい合成数 " ++ show c) (not (isPrime c))

  -- millerRabin / lucasStrong 単体
  forM_ [3, 5, 7, 11, 13, 17, 19, 23, 29, 31] $ \p -> do
    check t ("millerRabin 2 " ++ show p) (millerRabin p 2)
    check t ("lucasStrong " ++ show p) (lucasStrong p)
  forM_ [9, 15, 21, 25, 27, 33, 35, 39, 49, 51] $ \c ->
    check t ("lucasStrong 合成 " ++ show c) (not (lucasStrong c))
  forM_ [101, 103, 107, 109, 113, 1000003, 1000033, 2147483647] $ \p ->
    check t ("lucasStrong 大きめの素数 " ++ show p) (lucasStrong p)
  check t "millerRabin 2047 base2 は通ってしまう" (millerRabin 2047 2)
  check t "lucasStrong 2047 は落とす" (not (lucasStrong 2047))

-- ---------------------------------------------------------------------------
-- 3. Factor.Classic
-- ---------------------------------------------------------------------------

testClassic :: T -> IO ()
testClassic t = do
  -- trialDivision
  forM_ [2 .. 80] $ \n -> do
    let (fs, rest) = trialDivision n
    checkEq t ("trialDivision 積 " ++ show n) n (product fs * rest)
    check t ("trialDivision 素因数 " ++ show n) (all isPrime fs)
  let (fs1, r1) = trialDivision (2 ^ (10 :: Int) * 3 ^ (5 :: Int) * 7)
  checkEq t "trialDivision 2^10*3^5*7" (sort (replicate 10 2 ++ replicate 5 3 ++ [7]))
          (sort fs1)
  checkEq t "trialDivision 残り 1" 1 r1
  let (fs2, r2) = trialDivision (10 ^ (30 :: Int) + 1)
  check t "trialDivision 大きい数の積" (product fs2 * r2 == 10 ^ (30 :: Int) + 1)

  -- fermat（因数が近い合成数）
  forM_ [ (10007 * 10009, True), (99991 * 99989, True)
        , (1000003 * 1000033, True), (3 * 1000003, False) ] $ \(n, near) -> do
    let r = fermat 100000 n
    case r of
      Just f -> check t ("fermat " ++ show n) (n `mod` f == 0 && f > 1 && f < n)
      Nothing -> check t ("fermat 見つからない " ++ show n) (not near)

  -- pollardRho
  now <- getMonotonicTime
  forM_ [ 8051, 10403, 1000003 * 1000033, 999999937 * 999999893
        , 123456789012345678901 ] $ \n -> do
    r <- pollardRho n (mkGen 42) (now + 20)
    case r of
      Just f  -> check t ("pollardRho " ++ show n) (f > 1 && f < n && n `mod` f == 0)
      Nothing -> check t ("pollardRho 失敗 " ++ show n) False

-- ---------------------------------------------------------------------------
-- 4. Factor.PMinus1 / Factor.ECM
-- ---------------------------------------------------------------------------

testPm1Ecm :: T -> IO ()
testPm1Ecm t = do
  now <- getMonotonicTime
  -- p-1 が滑らかな素数を含む合成数
  let s2 = primesInRange 50000 500000
  forM_ [ 1000003 * 1000033, 2 ^ (31 :: Int) - 1, 4294967297 ] $ \n -> do
    r <- pollardPm1 n 50000 s2 (now + 30)
    case r of
      Just f  -> check t ("p-1 " ++ show n) (f > 1 && f < n && n `mod` f == 0)
      Nothing -> check t ("p-1 未発見 " ++ show n) True   -- 見つからないのは想定内
  -- ECM の前計算
  let setup = mkSetup (1000003 * 1000033) 2000
  check t "ECM setup B2" (b2ForB1 2000 == 100000)
  check t "ECM stage2 素数表が非空" (length (U.elems (esS2 setup)) > 100)
  check t "ecmSchedule が単調増加"
        (and (zipWith (<) (map (\(b, _, _) -> b) ecmSchedule)
                          (drop 1 (map (\(b, _, _) -> b) ecmSchedule))))
  -- ECM 本体（小さい因数なら数曲線で見つかる）
  forM_ [ 1000003 * 1000033, 999999937 * 999999893, 179424673 * 32452843 ] $ \n -> do
    let st = mkSetup n 11000
        try [] = Nothing
        try (s:ss) = case ecmCurve st s of
          Just f | f > 1 && f < n -> Just f
          _ -> try ss
    case try (map ((+ 6) . (`mod` 100000)) (take 60 (randStream 11))) of
      Just f  -> check t ("ECM " ++ show n) (n `mod` f == 0)
      Nothing -> check t ("ECM 未発見 " ++ show n) False

-- ---------------------------------------------------------------------------
-- 5. Factor.SIQS
-- ---------------------------------------------------------------------------

testSIQS :: T -> IO ()
testSIQS t = do
  checkEq t "siqsParams 30桁" (2000, 20000) (siqsParams 30)
  checkEq t "siqsParams 60桁" (30000, 65000) (siqsParams 60)
  check t "siqsParams は単調" (fst (siqsParams 40) <= fst (siqsParams 80))
  let semis = [ 10000019 * 10000079
              , 100000007 * 100000037
              , 3141592653589793 * 2718281828459045423
              , 32416190071 * 32416187567
              , 1000000000039 * 1000000000061
              ]
  forM_ semis $ \n -> do
    now <- getMonotonicTime
    r <- siqsFactor 2 silentLogger (now + 120) n
    case r of
      Just f  -> check t ("SIQS " ++ show n) (f > 1 && f < n && n `mod` f == 0)
      Nothing -> check t ("SIQS 失敗 " ++ show n) False

-- ---------------------------------------------------------------------------
-- 6. Factor.Parse
-- ---------------------------------------------------------------------------

testParse :: T -> IO ()
testParse t = do
  let ok src want = checkEq t ("parseExpr " ++ show src) (Right want) (parseExpr src)
      bad src = check t ("parseExpr エラー " ++ show src)
                      (either (const True) (const False) (parseExpr src))
  ok "0" 0
  ok "1" 1
  ok "42" 42
  ok "123456789012345678901234567890" 123456789012345678901234567890
  ok "2*3" 6
  ok "2*3*5*7" 210
  ok "2+3" 5
  ok "10-3" 7
  ok "10/3" 3
  ok "2^10" 1024
  ok "2^3^2" 512            -- 右結合
  ok "(2+3)*4" 20
  ok "2*(3+4)" 14
  ok "-5+8" 3
  ok "2^128+1" (2 ^ (128 :: Int) + 1)
  ok "10^30+7" (10 ^ (30 :: Int) + 7)
  ok " 12 34 " 1234
  ok "1,000,000" 1000000
  ok "3×5" 15
  ok "３＊７" 21
  ok "(10^10+19)*(10^10+33)" ((10 ^ (10 :: Int) + 19) * (10 ^ (10 :: Int) + 33))
  ok "2^0" 1
  ok "0*5" 0
  ok "((((7))))" 7
  bad ""
  bad "abc"
  bad "2+"
  bad "(2+3"
  bad "2^^3"
  bad "*3"
  bad "10/0"
  bad "2^-3"
  bad "2^999999999999"
  bad "12 34 xyz"
  -- ランダムな式の検算
  forM_ (take 40 (zip3 (randStream 21) (randStream 22) (randStream 23))) $ \(a, b, c) -> do
    let x = abs a `mod` 100000
        y = abs b `mod` 100000
        z = abs c `mod` 100
        src = show x ++ "*" ++ show y ++ "+" ++ show z
    checkEq t ("parseExpr ランダム " ++ src) (Right (x * y + z)) (parseExpr src)
  -- parseCommand
  checkEq t "parseCommand 単純" (Right (Command 100 Nothing)) (parseCommand "100")
  checkEq t "parseCommand time" (Right (Command 100 (Just 600))) (parseCommand "100 --time 600")
  checkEq t "parseCommand time 小数" (Right (Command 12 (Just 1.5)))
          (parseCommand "3*4 --time 1.5")
  check t "parseCommand エラー"
        (either (const True) (const False) (parseCommand "@@@"))

-- ---------------------------------------------------------------------------
-- 7. Factor.JSON / Factor.Report
-- ---------------------------------------------------------------------------

testJSON :: T -> IO ()
testJSON t = do
  let roundTrip v = checkEq t ("JSON round trip " ++ take 40 (render v))
                            (Just v) (parseJSON (render v))
  roundTrip JNull
  roundTrip (JBool True)
  roundTrip (JBool False)
  roundTrip (JInt 0)
  roundTrip (JInt (-17))
  roundTrip (JInt (10 ^ (40 :: Int)))
  roundTrip (JStr "")
  roundTrip (JStr "hello")
  roundTrip (JStr "日本語のテキスト")
  roundTrip (JStr "quote\" backslash\\ newline\n tab\t")
  roundTrip (JArr [])
  roundTrip (JArr [JInt 1, JInt 2, JInt 3])
  roundTrip (JArr [JStr "a", JArr [JInt 1], JObj [("k", JNull)]])
  roundTrip (JObj [])
  roundTrip (JObj [("a", JInt 1), ("b", JStr "x"), ("c", JBool False)])
  roundTrip (JObj [("nest", JObj [("deep", JArr [JInt 1, JNull])])])
  -- パース単体
  checkEq t "parseJSON 空白" (Just (JObj [("a", JInt 1)])) (parseJSON "  { \"a\" : 1 }  ")
  checkEq t "parseJSON 配列空白" (Just (JArr [JInt 1, JInt 2])) (parseJSON "[ 1 , 2 ]")
  checkEq t "parseJSON 小数" (Just (JNum 1.5)) (parseJSON "1.5")
  checkEq t "parseJSON 指数" (Just (JNum 1500.0)) (parseJSON "1.5e3")
  checkEq t "parseJSON \\u" (Just (JStr "A")) (parseJSON "\"\\u0041\"")
  forM_ ["", "{", "}", "[1,]", "[,1]", "{\"a\":1,}", "{\"a\"}", "tru", "01x"
        , "\"unterminated", "[1 2]"] $ \s ->
    checkEq t ("parseJSON 不正 " ++ show s) Nothing (parseJSON s)
  -- ヘルパ
  let obj = JObj [("x", JInt 5), ("s", JStr "7"), ("d", JNum 2.5)]
  checkEq t "lookupJ" (Just (JInt 5)) (lookupJ "x" obj)
  checkEq t "lookupJ 不在" Nothing (lookupJ "zz" obj)
  checkEq t "asString" (Just "7") (asString (JStr "7"))
  checkEq t "asString from int" (Just "5") (asString (JInt 5))
  checkEq t "asNumber" (Just 2.5) (asNumber (JNum 2.5))
  checkEq t "asNumber from int" (Just 5.0) (asNumber (JInt 5))
  checkEq t "asNumber from str" (Just 3.0) (asNumber (JStr "3"))
  -- エスケープが再パース可能か（ランダム文字列）
  forM_ (take 30 (randStream 31)) $ \r -> do
    let s = map (\i -> toEnum (32 + fromInteger ((r + toInteger i) `mod` 90))) [0 .. 9 :: Int]
    checkEq t "JSON 文字列 round trip" (Just (JStr s)) (parseJSON (render (JStr s)))

testReport :: T -> IO ()
testReport t = do
  checkEq t "groupFactors 空" [] (groupFactors [])
  checkEq t "groupFactors 単純" [(2, 3), (3, 1)] (groupFactors [2, 2, 2, 3])
  checkEq t "groupFactors 単独" [(7, 1)] (groupFactors [7])
  checkEq t "groupFactors 大量" [(2, 10)] (groupFactors (replicate 10 2))
  let fr = FactorResult [2, 2, 3] [] 1.5
      j = resultJSON "12" 12 fr ["log1"]
  check t "resultJSON ok" (lookupJ "ok" j == Just (JBool True))
  check t "resultJSON value" (lookupJ "value" j == Just (JStr "12"))
  check t "resultJSON digits" (lookupJ "digits" j == Just (JInt 2))
  check t "resultJSON verified" (lookupJ "verified" j == Just (JBool True))
  check t "resultJSON complete" (lookupJ "complete" j == Just (JBool True))
  check t "resultJSON は再パースできる" (parseJSON (render j) == Just j)
  let je = errorJSON "boom"
  check t "errorJSON" (lookupJ "ok" je == Just (JBool False))
  check t "errorJSON message" (lookupJ "error" je == Just (JStr "boom"))
  let frU = FactorResult [3] [77] 0.5
      ju = resultJSON "231" 231 frU []
  check t "resultJSON 未解決あり" (lookupJ "complete" ju == Just (JBool False))
  check t "resultJSON 未解決でも検算 OK" (lookupJ "verified" ju == Just (JBool True))
  -- summarize
  check t "summarize 素数" (any (elem '素') (summarize 7 (FactorResult [7] [] 0.1)))
  check t "summarize 合成数" (length (summarize 12 (FactorResult [2,2,3] [] 0.1)) >= 3)

-- ---------------------------------------------------------------------------
-- 8. Factor.Engine（エンドツーエンド）
-- ---------------------------------------------------------------------------

testEngine :: T -> IO ()
testEngine t = do
  let cfg = defaultConfig { cfgWorkers = 2, cfgBudget = 60, cfgVerbose = False }
      verify n fr = do
        let fs = frFactors fr
        checkEq t ("engine 積 " ++ show n) n (product (fs ++ frUnresolved fr))
        check t ("engine 素因数 " ++ show n) (all isPrime fs)
        check t ("engine 未解決なし " ++ show n) (null (frUnresolved fr))
        check t ("engine 昇順 " ++ show n) (fs == sort fs)

  -- 小さい数を総当たり
  forM_ [2 .. 60] $ \n -> do
    fr <- factorize cfg silentLogger n
    checkEq t ("engine 小 " ++ show n) (refFactor n) (frFactors fr)

  -- 特殊な形
  let specials =
        [ 1, 2, 3, 4, 1024, 6561, 1000000, 999999999989
        , 2 ^ (61 :: Int) - 1
        , 2 ^ (64 :: Int)
        , 3 ^ (40 :: Int)
        , 6 ^ (30 :: Int)
        , 10 ^ (20 :: Int)
        , 561 * 1105
        , 65537 * 65539
        , 2305843009213693951
        , 4294967297
        , 618970019642690137449562111
        , 1000003 * 1000033 * 1000037
        , 999999937 * 999999893
        , 12345678901234567
        , 179424673 * 32452843 * 15485863
        ]
  forM_ specials $ \n -> when (n >= 2) $ do
    fr <- factorize cfg silentLogger n
    verify n fr

  -- ランダムな合成数（小さい素因数の積）
  let primesPool = [ toInteger p | p <- take 2000 (drop 100 smallPrimesList) ]
      pick i = primesPool !! (fromInteger (abs i) `mod` length primesPool)
  forM_ (take 15 (zip3 (randStream 41) (randStream 42) (randStream 43))) $ \(a, b, c) -> do
    let n = pick a * pick b * pick c
    fr <- factorize cfg silentLogger n
    verify n fr

  -- 1 未満は空の結果
  fr0 <- factorize cfg silentLogger 1
  checkEq t "engine 1" [] (frFactors fr0)
  frNeg <- factorize cfg silentLogger 0
  checkEq t "engine 0" [] (frFactors frNeg)

  -- 予算切れでも矛盾しない結果を返す（検算が通る）
  let hard = 1000000000000000000000000000000000000000000000000000000000057
                * 100000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000121
      tiny = defaultConfig { cfgWorkers = 1, cfgBudget = 1, cfgVerbose = False
                           , cfgUseSIQS = False }
  frHard <- factorize tiny silentLogger hard
  checkEq t "engine 予算切れでも積は一致" hard
          (product (frFactors frHard ++ frUnresolved frHard))
  check t "engine 予算切れは未解決を返す"
        (not (null (frUnresolved frHard)) || all isPrime (frFactors frHard))

-- ---------------------------------------------------------------------------
-- main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetBuffering stdout LineBuffering
  t <- newT
  putStrLn "=== prime-factorization テストスイート ==="
  t0 <- getMonotonicTime
  group t "Arith" (testArith t)
  group t "Primes" (testPrimes t)
  group t "Classic" (testClassic t)
  group t "PMinus1/ECM" (testPm1Ecm t)
  group t "SIQS" (testSIQS t)
  group t "Parse" (testParse t)
  group t "JSON" (testJSON t)
  group t "Report" (testReport t)
  group t "Engine" (testEngine t)
  t1 <- getMonotonicTime
  s <- readIORef t
  putStrLn ""
  putStrLn $ "合計 " ++ show (stTotal s) ++ " 件 / 失敗 " ++ show (stFailed s)
             ++ " (" ++ showSecs (t1 - t0) ++ ")"
  unless (null (stMsgs s)) $ do
    putStrLn "--- 失敗したケース (最大 40 件) ---"
    forM_ (stMsgs s) putStrLn
  if stFailed s == 0 then exitSuccess else exitFailure
