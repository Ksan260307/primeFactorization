-- | 依存を network だけに抑えた最小限の HTTP/1.1 サーバ。
--   1 リクエスト 1 コネクション（Connection: close）で十分な用途に限定する。
module Http
  ( Request(..)
  , Response(..)
  , runServer
  , mkResponse
  ) where

import Control.Concurrent (forkFinally)
import Control.Exception (SomeException, bracket, catch, throwIO)
import Control.Monad (forever, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit, isSpace, toLower)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.IO (hPutStrLn, stderr)

data Request = Request
  { reqMethod :: String
  , reqPath   :: String
  , reqQuery  :: String
  , reqBody   :: B.ByteString
  } deriving (Show)

data Response = Response
  { resStatus      :: Int
  , resContentType :: String
  , resBody        :: B.ByteString
  }

mkResponse :: Int -> String -> B.ByteString -> Response
mkResponse = Response

-- | 指定ホスト・ポートで待ち受け、各接続を軽量スレッドで処理する。
runServer :: String -> Int -> (Request -> IO Response) -> IO ()
runServer host port handler = withSocketsDo $
  bracket open close acceptLoop
  where
    open = do
      let hints = defaultHints { addrFlags = [AI_PASSIVE]
                               , addrSocketType = Stream }
      addrs <- getAddrInfo (Just hints) (Just host) (Just (show port))
      case addrs of
        [] -> throwIO (userError ("解決できないアドレスです: " ++ host))
        (addr:_) -> do
          s <- socket (addrFamily addr) (addrSocketType addr) (addrProtocol addr)
          setSocketOption s ReuseAddr 1
          bind s (addrAddress addr)
          listen s 64
          return s

    acceptLoop s = forever $ do
      (conn, _) <- accept s
      void $ forkFinally (serve conn) (\_ -> close conn `catch` ignoreEx)

    serve conn = do
      mreq <- readRequest conn
      case mreq of
        Nothing -> sendAll conn (renderResponse (mkResponse 400 "text/plain; charset=utf-8"
                                                   (BC.pack "bad request")))
        Just req -> do
          res <- handler req `catch` \e -> do
            hPutStrLn stderr ("handler error: " ++ show (e :: SomeException))
            return (mkResponse 500 "text/plain; charset=utf-8" (BC.pack "internal error"))
          sendAll conn (renderResponse res)

    ignoreEx :: SomeException -> IO ()
    ignoreEx _ = return ()

-- | ヘッダ終端まで読み、Content-Length 分のボディを追加で読む。
readRequest :: Socket -> IO (Maybe Request)
readRequest conn = loop B.empty
  where
    sep = BC.pack "\r\n\r\n"
    limit = 8 * 1024 * 1024

    loop buf
      | B.length buf > limit = return Nothing
      | otherwise =
          let (hdr, rest) = B.breakSubstring sep buf
          in if B.null rest
               then do
                 chunk <- recv conn 16384
                 if B.null chunk then return Nothing else loop (B.append buf chunk)
               else finish hdr (B.drop 4 rest)

    finish hdr body0 = do
      let headerText = BC.unpack hdr
          ls = lines (map (\c -> if c == '\r' then '\n' else c) headerText)
          nonEmpty = filter (not . null) ls
      case nonEmpty of
        [] -> return Nothing
        (reqLine : hs) -> do
          let ws = words reqLine
          case ws of
            (m : target : _) -> do
              let clen = contentLength hs
              -- curl は 1KB を超えるボディで Expect: 100-continue を送ってくる
              when (expects100 hs && B.length body0 < clen) $
                sendAll conn (BC.pack "HTTP/1.1 100 Continue\r\n\r\n")
              body <- readBody body0 clen
              let (path, query) = break (== '?') target
              return (Just (Request (map toUpper' m) path (drop 1 query) body))
            _ -> return Nothing

    toUpper' c = if c >= 'a' && c <= 'z' then toEnum (fromEnum c - 32) else c

    contentLength hs =
      case [ v | h <- hs
               , let (k, v0) = break (== ':') h
               , map toLower (trim k) == "content-length"
               , let v = filter isDigit v0
               , not (null v) ] of
        (v:_) -> read v :: Int
        []    -> 0

    expects100 hs = or [ map toLower (trim v) == "100-continue"
                       | h <- hs
                       , let (k, v0) = break (== ':') h
                       , map toLower (trim k) == "expect"
                       , let v = drop 1 v0 ]

    trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

    readBody acc want
      | B.length acc >= want = return (B.take want acc)
      | otherwise = do
          chunk <- recv conn 65536
          if B.null chunk then return acc else readBody (B.append acc chunk) want

renderResponse :: Response -> B.ByteString
renderResponse (Response st ct body) = B.append (BC.pack headers) body
  where
    headers = unlines'
      [ "HTTP/1.1 " ++ show st ++ " " ++ statusText st
      , "Content-Type: " ++ ct
      , "Content-Length: " ++ show (B.length body)
      , "Access-Control-Allow-Origin: *"
      , "Access-Control-Allow-Headers: Content-Type"
      , "Access-Control-Allow-Methods: GET, POST, OPTIONS"
      , "Cache-Control: no-store"
      , "Connection: close"
      , ""
      ]
    unlines' = concatMap (++ "\r\n")

statusText :: Int -> String
statusText 200 = "OK"
statusText 204 = "No Content"
statusText 400 = "Bad Request"
statusText 404 = "Not Found"
statusText 405 = "Method Not Allowed"
statusText 413 = "Payload Too Large"
statusText 429 = "Too Many Requests"
statusText 500 = "Internal Server Error"
statusText _   = "OK"
