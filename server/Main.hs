-- | 素因数分解エンジンの HTTP サーバ。Web UI を同梱している。
--
--   起動:  pf-server [--port 8080] [--host 0.0.0.0] [--max-time 3600] [--jobs 2]
--   API :  POST /api/factor  {"input":"2^128+1","budget":120}
module Main (main) where

import Control.Concurrent.QSem
import Control.Exception (bracket_)
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.IORef
import Data.Maybe (fromMaybe)
import GHC.Conc (getNumProcessors)
import System.Environment (getArgs, lookupEnv)
import System.IO

import Assets (indexHtml)
import Factor.Engine (factorize)
import Factor.JSON
import Factor.Parse (Command(..), parseCommand)
import Factor.Report (errorJSON, resultJSON)
import Factor.Types
import Http

data Opts = Opts
  { optPort    :: Int
  , optHost    :: String
  , optMaxTime :: Double
  , optJobs    :: Int
  , optWorkers :: Maybe Int
  }

defaults :: Opts
defaults = Opts 8080 "0.0.0.0" 3600 2 Nothing

parseOpts :: [String] -> Opts -> Opts
parseOpts [] o = o
parseOpts ("--port":v:r) o     = parseOpts r o { optPort = read v }
parseOpts ("-p":v:r) o         = parseOpts r o { optPort = read v }
parseOpts ("--host":v:r) o     = parseOpts r o { optHost = v }
parseOpts ("--max-time":v:r) o = parseOpts r o { optMaxTime = read v }
parseOpts ("--jobs":v:r) o     = parseOpts r o { optJobs = read v }
parseOpts ("--workers":v:r) o  = parseOpts r o { optWorkers = Just (read v) }
parseOpts (_:r) o              = parseOpts r o

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  hSetBuffering stdout LineBuffering
  args <- getArgs
  envPort <- lookupEnv "PORT"
  nproc <- getNumProcessors
  let o0 = parseOpts args defaults
      o = o0 { optPort = maybe (optPort o0) read envPort }
      workers = fromMaybe nproc (optWorkers o)
  sem <- newQSem (max 1 (optJobs o))
  putStrLn "======================================================="
  putStrLn " 素因数分解エンジン HTTP サーバ (Haskell / ECM + SIQS)"
  putStrLn "======================================================="
  putStrLn $ " URL          : http://localhost:" ++ show (optPort o) ++ "/"
  putStrLn $ " 待受         : " ++ optHost o ++ ":" ++ show (optPort o)
  putStrLn $ " 並列スレッド : " ++ show workers
  putStrLn $ " 同時実行数   : " ++ show (optJobs o)
  putStrLn $ " 最大予算     : " ++ show (round (optMaxTime o) :: Int) ++ " 秒"
  putStrLn " 停止は Ctrl-C"
  runServer (optHost o) (optPort o) (route o workers sem)

route :: Opts -> Int -> QSem -> Request -> IO Response
route o workers sem req =
  case (reqMethod req, reqPath req) of
    ("OPTIONS", _)          -> return (mkResponse 204 "text/plain" B.empty)
    ("GET", "/")            -> return html
    ("GET", "/index.html")  -> return html
    ("GET", "/api/health")  -> return (json 200 healthJSON)
    ("POST", "/api/factor") -> handleFactor o workers sem req
    ("GET", _)              -> return (json 404 (errorJSON "not found"))
    _                       -> return (json 405 (errorJSON "method not allowed"))
  where
    html = mkResponse 200 "text/html; charset=utf-8" indexHtml
    healthJSON = JObj
      [ ("ok", JBool True)
      , ("service", JStr "prime-factorization")
      , ("version", JStr "0.2.0.0")
      , ("workers", JInt (toInteger workers))
      , ("maxBudget", JNum (optMaxTime o))
      ]

json :: Int -> JValue -> Response
json st v = mkResponse st "application/json; charset=utf-8" (encodeUtf8 (render v))

encodeUtf8 :: String -> B.ByteString
encodeUtf8 = TE.encodeUtf8 . T.pack

decodeUtf8 :: B.ByteString -> String
decodeUtf8 = T.unpack . TE.decodeUtf8With TEE.lenientDecode

handleFactor :: Opts -> Int -> QSem -> Request -> IO Response
handleFactor o workers sem req =
  case parseJSON (decodeUtf8 (reqBody req)) of
    Nothing -> return (json 400 (errorJSON "JSON として解釈できません"))
    Just v -> do
      let input = fromMaybe "" (lookupJ "input" v >>= asString)
          budget = clamp (fromMaybe 60 (lookupJ "budget" v >>= asNumber))
          reqWorkers = maybe workers (max 1 . min 64 . round)
                             (lookupJ "workers" v >>= asNumber)
      case parseCommand input of
        Left err -> return (json 400 (errorJSON ("入力エラー: " ++ err)))
        Right cmd
          | cmdValue cmd < 2 ->
              return (json 400 (errorJSON "2 以上の整数を入力してください"))
          | length (show (cmdValue cmd)) > 1000 ->
              return (json 400 (errorJSON "1000 桁を超える入力には対応していません"))
          | otherwise -> bracket_ (waitQSem sem) (signalQSem sem) $ do
              let target = cmdValue cmd
                  budget' = maybe budget clamp (cmdTime cmd)
                  cfg = defaultConfig { cfgWorkers = reqWorkers
                                      , cfgBudget = budget'
                                      , cfgVerbose = False }
              logsRef <- newIORef []
              let logger m = modifyIORef' logsRef (m :)
              putStrLn $ "[factor] " ++ show (length (show target)) ++ " 桁 / 予算 "
                         ++ show (round budget' :: Int) ++ " 秒"
              fr <- factorize cfg logger target
              logs <- reverse <$> readIORef logsRef
              return (json 200 (resultJSON input target fr logs))
  where
    clamp b = max 1 (min (optMaxTime o) b)
