{-# LANGUAGE BangPatterns #-}

-- | 分解エンジン本体。各アルゴリズムを「安い順・当たりやすい順」に投入し、
--   時間予算内で完全分解を目指す。到達できない場合は素直に未分解として返す。
module Factor.Engine
  ( factorize
  , factorizeDefault
  , summarize
  ) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar
import Control.Monad (forM, unless)
import Data.IORef
import Data.List (sort)
import GHC.Clock (getMonotonicTime)
import Numeric (showFFloat)

import Factor.Arith (Gen, mkGen, perfectPower, randomR, splitGen)
import Factor.Classic (fermat, pollardRho, trialDivision)
import Factor.ECM (b2ForB1, ecmCurve, ecmSchedule, mkSetup)
import Factor.PMinus1 (pollardPm1)
import Factor.Primes (isPrime, primesInRange)
import Factor.SIQS (siqsFactor)
import Factor.Types

-- | 既定設定での分解。
factorizeDefault :: Integer -> IO FactorResult
factorizeDefault = factorize defaultConfig silentLogger

-- | 完全分解を試みる。
factorize :: Config -> Logger -> Integer -> IO FactorResult
factorize cfg logg n0
  | n0 < 2 = return (FactorResult [] [] 0)
  | otherwise = do
      t0 <- getMonotonicTime
      let deadline = t0 + cfgBudget cfg
          (small, rest) = trialDivision n0
      unless (null small) $
        logg $ "  試し割り: " ++ show (length small) ++ " 個の小さい素因数を除去"
      (fs, un) <- work deadline (expand rest) small []
      t1 <- getMonotonicTime
      return (FactorResult (sort fs) (sort un) (t1 - t0))
  where
    gen0 = mkGen 0xC0FFEE1234567

    -- 完全冪なら底に展開しておく
    expand m
      | m <= 1 = []
      | otherwise = case perfectPower m of
          Just (b, e) -> replicate e b
          Nothing     -> [m]

    work _ [] acc unres = return (acc, unres)
    work deadline (m:ms) acc unres
      | m == 1     = work deadline ms acc unres
      | isPrime m  = work deadline ms (m : acc) unres
      | otherwise  = do
          let (small, rest) = trialDivision m
              acc' = small ++ acc
          if rest == 1 then work deadline ms acc' unres
          else if isPrime rest then work deadline ms (rest : acc') unres
          else case perfectPower rest of
            Just (b, e) -> work deadline (replicate e b ++ ms) acc' unres
            Nothing -> do
              now <- getMonotonicTime
              if now > deadline
                then work deadline ms acc' (rest : unres)
                else do
                  let g = splitGen (length ms + length acc') gen0
                  mf <- findFactor cfg logg deadline g rest
                  case mf of
                    Just f | f > 1 && f < rest ->
                      work deadline (f : rest `div` f : ms) acc' unres
                    _ -> work deadline ms acc' (rest : unres)

-- | 合成数 m から非自明な因数を 1 つ取り出す。
findFactor :: Config -> Logger -> Deadline -> Gen -> Integer -> IO (Maybe Integer)
findFactor cfg logg deadline gen m = do
  let digits = length (show m)
  logg $ "  [対象] " ++ show digits ++ " 桁の合成数を攻撃します"
  -- (a) Fermat 法: 2 因数が近い場合のみ即決
  case fermat (fermatIters digits) m of
    Just f | f > 1 && f < m -> found "Fermat 法" f
    _ -> do
      -- (b) Pollard rho
      now <- getMonotonicTime
      rr <- pollardRho m gen (min deadline (now + rhoBudget digits))
      case rr of
        Just f | f > 1 && f < m -> found "Pollard rho" f
        _ -> do
          -- (c) Pollard p-1
          now2 <- getMonotonicTime
          pr <- if now2 >= deadline then return Nothing else do
                  logg "    [p-1] B1=10^6 で滑らかな p-1 を探索"
                  pollardPm1 m 1000000 (primesInRange 1000000 5000000)
                             (min deadline (now2 + pm1Budget digits))
          case pr of
            Just f | f > 1 && f < m -> found "Pollard p-1" f
            _ -> do
              -- (d) 浅い ECM -> SIQS -> 深い ECM
              --   SIQS が使えるサイズなら ECM は「小さい因数の拾い上げ」に留めて
              --   早めに SIQS へ渡す。SIQS は最小素因数の大きさに依存しないので、
              --   バランス型の半素数では深い ECM より圧倒的に速い。
              let shallowLevels
                    | not (cfgUseSIQS cfg)              = length ecmSchedule
                    | digits <= cfgSIQSMaxDig cfg - 15  = 2
                    | digits <= cfgSIQSMaxDig cfg       = 4
                    | otherwise                         = length ecmSchedule
                  (shallow, deep) = splitAt shallowLevels ecmSchedule
              e1 <- ecmLevels cfg logg deadline gen m shallow
              case e1 of
                Just f -> found "ECM" f
                Nothing -> do
                  s <- siqsStage cfg logg deadline m digits
                  case s of
                    Just f -> found "SIQS" f
                    Nothing -> do
                      e2 <- ecmLevels cfg logg deadline gen m deep
                      case e2 of
                        Just f  -> found "ECM (深掘り)" f
                        Nothing -> return Nothing
  where
    found name f = do
      logg $ "    => " ++ name ++ " が因数 " ++ show f ++ " を発見"
      return (Just f)

    -- 各手法の予算。rho は 15 桁程度までの因数にしか効かないので長く回さない。
    -- 予算全体が小さいときはさらに切り詰める。
    budgetShare frac cap = max 1 (min cap (cfgBudget cfg * frac))
    fermatIters d | d <= 40   = 200000
                  | d <= 100  = 60000
                  | otherwise = 20000
    rhoBudget d | d <= 22   = budgetShare 0.15 8
                | d <= 60   = budgetShare 0.08 5
                | otherwise = budgetShare 0.05 3
    pm1Budget d | d <= 60   = budgetShare 0.10 6
                | otherwise = budgetShare 0.06 4

-- | SIQS を起動する（桁数が上限以下のときのみ）。
siqsStage :: Config -> Logger -> Deadline -> Integer -> Int -> IO (Maybe Integer)
siqsStage cfg logg deadline m digits
  | not (cfgUseSIQS cfg) = return Nothing
  | digits > cfgSIQSMaxDig cfg = do
      logg $ "    [SIQS] " ++ show digits ++ " 桁は SIQS の実用範囲外なのでスキップ"
      return Nothing
  | otherwise = do
      now <- getMonotonicTime
      -- 大きい合成数では SIQS が予算を食い尽くしかねないので、
      -- 残り時間の一部だけ渡して、割れなければ深い ECM に機会を残す。
      let remain = deadline - now
          share | digits <= 85 = remain
                | otherwise    = remain * 0.6
      if now >= deadline then return Nothing
        else siqsFactor (cfgWorkers cfg) logg (now + share) m

-- | ECM をスケジュールに沿って回す。
ecmLevels :: Config -> Logger -> Deadline -> Gen -> Integer
          -> [(Int, Int, Int)] -> IO (Maybe Integer)
ecmLevels cfg logg deadline gen m = go gen
  where
    workers = max 1 (cfgWorkers cfg)
    go _ [] = return Nothing
    go g ((b1, curves, reach) : rest) = do
      now <- getMonotonicTime
      if now >= deadline then return Nothing else do
        logg $ "    [ECM] B1=" ++ show b1 ++ " B2=" ++ show (b2ForB1 b1)
               ++ " (~" ++ show reach ++ "桁級の因数) 曲線 " ++ show curves
               ++ " 本 / " ++ show workers ++ " スレッド"
        let setup = mkSetup m b1
            (sigmas, g') = randomSigmas curves g
        r <- parallelSearch workers sigmas (ecmCurve setup) deadline
        case r of
          Just f | f > 1 && f < m -> return (Just f)
          _ -> go g' rest

    randomSigmas k g = goS k g []
      where
        goS 0 gg acc = (acc, gg)
        goS i gg acc = let (s, gg') = randomR (6, 2 ^ (31 :: Int)) gg
                       in goS (i - 1) gg' (s : acc)

-- | 純粋な探索関数を複数スレッドで走らせ、最初に見つかった因数を返す。
parallelSearch :: Int -> [a] -> (a -> Maybe Integer) -> Deadline -> IO (Maybe Integer)
parallelSearch nthreads jobs job deadline = do
  qref <- newIORef jobs
  out  <- newEmptyMVar
  tids <- forM [1 .. nthreads] $ \_ -> forkIO (worker qref out)
  r <- collect (length tids) out
  mapM_ killThread tids
  return r
  where
    worker qref out = loop
      where
        loop = do
          mj <- atomicModifyIORef' qref $ \xs -> case xs of
                  []     -> ([], Nothing)
                  (y:ys) -> (ys, Just y)
          case mj of
            Nothing -> putMVar out Nothing
            Just a  -> do
              now <- getMonotonicTime
              if now > deadline
                then putMVar out Nothing
                else case job a of
                  Just f  -> f `seq` putMVar out (Just f)
                  Nothing -> loop
    collect 0 _ = return Nothing
    collect k out = do
      r <- takeMVar out
      case r of
        Just f  -> return (Just f)
        Nothing -> collect (k - 1 :: Int) out

-- | 結果を人間向けの複数行テキストにまとめる。
summarize :: Integer -> FactorResult -> [String]
summarize target fr =
  case (frFactors fr, frUnresolved fr) of
    ([p], []) | p == target ->
      [show target ++ " は素数です。(" ++ secs ++ ")"]
    _ ->
      [ show target
      , "  = " ++ joinParts
      , "(所要 " ++ secs ++ ", 検算 " ++ (if verified then "OK" else "NG") ++ ")"
      ] ++ note
  where
    fs = frFactors fr
    un = frUnresolved fr
    secs = showFixed (frElapsed fr) ++ "秒"
    parts = map show fs ++ map (\u -> show u ++ " (未分解の合成数)") un
    joinParts = intercalate' "\n  * " parts
    verified = product (fs ++ un) == target
    note
      | null un = []
      | otherwise =
          [ ""
          , "[正直な報告] 残った合成数は今回の予算では分解できませんでした。"
          , "  未分解の合成数は " ++ show maxDig ++ " 桁です。"
          , "  このエンジンの現実的な到達範囲:"
          , "    ・ECM  … 最小の素因数が ~40〜50 桁程度まで"
          , "    ・SIQS … 合成数全体が ~80 桁程度まで（最小素因数の大きさに依存しない）"
          ] ++ rsaNote ++
          [ "  予算を延ばして再挑戦するには --time 秒数 を付けてください（例: --time 3600）。" ]
    maxDig = if null un then 0 else maximum (map (length . show) un)
    rsaNote
      | maxDig >= 110 =
          [ "  もしこれが 2 つの大きな素数の積（RSA 型）なら、一般数体篩が必要な領域で、"
          , "  本実装では分解できません（世界記録の RSA-250 = 250 桁で約 2700 コア年）。"
          ]
      | otherwise = []
    intercalate' sep = foldr1 (\a b -> a ++ sep ++ b)

showFixed :: Double -> String
showFixed x = showFFloat (Just 2) x ""
