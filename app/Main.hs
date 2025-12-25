module Main where

import Control.Exception (handle)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)

main :: IO ()
main = withSocketsDo $ do
  addr <- resolve "8080"
  sock <- open addr
  putStrLn "Listening on port 8080"
  serve sock

resolve :: ServiceName -> IO AddrInfo
resolve port = do
  let hints =
        defaultHints
          { addrFlags = [AI_PASSIVE],
            addrSocketType = Stream
          }
  head <$> getAddrInfo (Just hints) Nothing (Just port)

open :: AddrInfo -> IO Socket
open addr = do
  sock <- socket (addrFamily addr) (addrSocketType addr) (addrProtocol addr)
  setSocketOption sock ReuseAddr 1
  bind sock (addrAddress addr)
  listen sock 10
  return sock

serve :: Socket -> IO ()
serve sock = do
  (conn, peer) <- accept sock
  putStrLn $ "Connection from" ++ show peer
  Main.handle conn
  close conn
  serve sock

handle :: Socket -> IO ()
handle conn = do
  msg <- recv conn 4096
  C.putStrLn msg
  respond conn

praseRequestLine :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
praseRequestLine req =
  case C.words (C.takeWhile (/= '\r') req) of
    (method : path : _) -> Just (method, path)
    _ -> Nothing

respond :: Socket -> IO ()
respond conn = do
  let responseBody = C.pack "<h1>Hello, Haskell WSGI!</h1>"
      response =
        C.pack "HTTP/1.1 200 OK\r\n"
          <> C.pack "Content-Type: text/html; charset=UTF-8\r\n"
          <> C.pack "Content-Length: "
          <> C.pack (show (BS.length responseBody))
          <> C.pack "\r\n"
          <> C.pack "\r\n"
          <> responseBody

  sendAll conn response