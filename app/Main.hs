-- | コマンドラインインタフェース。
--
--   使い方:
--     pf 12345678901234567
--     pf "2^128+1" --time 300
--     pf 1234567891011 --json
--     pf                      (対話モード)
module Main (main) where

import Control.Monad (forM_, unless)
import Data.IORef
import Data.List (partition, sort)
import Data.Maybe (fromMaybe)
import GHC.Conc (getNumProcessors)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO

import Factor.Engine (factorize, summarize)
import Factor.Primes (isPrime)
import Factor.SIQS (siqsFactor)
import GHC.Clock (getMonotonicTime)
import Factor.JSON (render)
import Factor.Parse (Command(..), parseCommand)
import Factor.Report (errorJSON, resultJSON)
import Factor.Types

data Options = Options
  { optExpr    :: Maybe String
  , optTime    :: Maybe Double
  , optWorkers :: Maybe Int
  , optJSON    :: Bool
  , optQuiet   :: Bool
  , optHelp    :: Bool
  , optSIQS    :: Bool
  }

defaultOptions :: Options
defaultOptions = Options Nothing Nothing Nothing False False False False

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go o [] = Right o
    go o (a:rest) = case a of
      "--time"    -> withArg rest (\v r -> go o { optTime = Just (read v) } r)
      "-t"        -> withArg rest (\v r -> go o { optTime = Just (read v) } r)
      "--workers" -> withArg rest (\v r -> go o { optWorkers = Just (read v) } r)
      "-w"        -> withArg rest (\v r -> go o { optWorkers = Just (read v) } r)
      "--json"    -> go o { optJSON = True } rest
      "--siqs"    -> go o { optSIQS = True } rest
      "--quiet"   -> go o { optQuiet = True } rest
      "-q"        -> go o { optQuiet = True } rest
      "--help"    -> go o { optHelp = True } rest
      "-h"        -> go o { optHelp = True } rest
      _ | take 1 a == "-" && length a > 1 -> Left ("不明なオプション: " ++ a)
        | otherwise -> go o { optExpr = Just (maybe a (++ " " ++ a) (optExpr o)) } rest
    withArg [] _ = Left "オプションに値が必要です"
    withArg (v:r) k = k v r

usage :: String
usage = unlines
  [ "高速素因数分解エンジン (Haskell / ECM + SIQS)"
  , ""
  , "使い方:"
  , "  pf <式> [オプション]      式を分解する"
  , "  pf                        対話モード"
  , ""
  , "式の例:  12345678901234567 / 3*5*7 / 2^128+1 / (10^30+7)*(10^20+3)"
  , ""
  , "オプション:"
  , "  -t, --time <秒>      時間予算 (既定 120)"
  , "  -w, --workers <数>   並列スレッド数 (既定: 論理コア数)"
  , "      --json           JSON で出力"
  , "  -q, --quiet          進捗ログを出さない"
  , "      --siqs           SIQS だけで分解する (ベンチマーク・検証用)"
  , "  -h, --help           このヘルプ"
  ]

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case parseArgs args of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right opts
      | optHelp opts -> putStr usage >> exitSuccess
      | otherwise -> do
          nproc <- getNumProcessors
          let cfg = defaultConfig
                { cfgWorkers = fromMaybe nproc (optWorkers opts)
                , cfgBudget  = fromMaybe 120 (optTime opts)
                , cfgVerbose = not (optQuiet opts)
                }
          case optExpr opts of
            Just e  -> runOnce cfg opts e
            Nothing -> repl cfg opts

runOnce :: Config -> Options -> String -> IO ()
runOnce cfg opts input = do
  logsRef <- newIORef []
  let logger msg = do
        modifyIORef' logsRef (msg :)
        unless (optJSON opts || not (cfgVerbose cfg)) $ putStrLn msg
  case parseCommand input of
    Left err
      | optJSON opts -> putStrLn (render (errorJSON err))
      | otherwise    -> hPutStrLn stderr ("入力エラー: " ++ err) >> exitFailure
    Right cmd -> do
      let target = cmdValue cmd
          cfg' = cfg { cfgBudget = fromMaybe (cfgBudget cfg) (cmdTime cmd) }
      if target < 2
        then reportError "2 以上の整数を入力してください"
        else do
          unless (optJSON opts) $
            putStrLn $ "--- 計算開始 (" ++ show (length (show target)) ++ " 桁, 予算 "
                       ++ show (round (cfgBudget cfg') :: Int) ++ " 秒, "
                       ++ show (cfgWorkers cfg') ++ " スレッド) ---"
          fr <- if optSIQS opts
                  then siqsOnly cfg' logger target
                  else factorize cfg' logger target
          logs <- reverse <$> readIORef logsRef
          if optJSON opts
            then putStrLn (render (resultJSON input target fr logs))
            else do
              putStrLn ""
              forM_ (summarize target fr) putStrLn
  where
    reportError msg
      | optJSON opts = putStrLn (render (errorJSON msg))
      | otherwise    = hPutStrLn stderr msg >> exitFailure

-- | SIQS 単体で 1 因数を取り出す（性能検証用）。
siqsOnly :: Config -> Logger -> Integer -> IO FactorResult
siqsOnly cfg logger target = do
  t0 <- getMonotonicTime
  r <- siqsFactor (cfgWorkers cfg) logger (t0 + cfgBudget cfg) target
  t1 <- getMonotonicTime
  return $ case r of
    Just f  -> let (ps, cs) = partition isPrime [f, target `div` f]
               in FactorResult (sort ps) (sort cs) (t1 - t0)
    Nothing -> FactorResult [] [target] (t1 - t0)

repl :: Config -> Options -> IO ()
repl cfg opts = do
  putStrLn "======================================================="
  putStrLn " 高速素因数分解エンジン (Haskell / ECM 並列 + SIQS)"
  putStrLn "======================================================="
  putStrLn " 数字 / a*b / a^b / 2^128+1 などを入力してください。"
  putStrLn " 時間制限:  <式> --time 600     終了: exit"
  loop
  where
    loop = do
      putStr "\n> 割りたい数字を入力してください: "
      hFlush stdout
      eof <- isEOF
      if eof then putStrLn "" else do
        line <- getLine
        let s = trim line
        if s `elem` ["exit", "quit", ":q"]
          then putStrLn ">> 終了します。"
          else do
            unless (null s) $ runOnce cfg opts s
            loop
    trim = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse
