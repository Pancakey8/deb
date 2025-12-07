module Main (main) where
import           Control.Concurrent             (dupChan, forkFinally, forkIO,
                                                 killThread, newChan, readChan,
                                                 writeChan)
import           Control.Concurrent.Chan        (Chan)
import           Control.Exception              (AsyncException (ThreadKilled),
                                                 throwIO)
import           Control.Monad                  (forever, void)
import qualified Data.ByteString.Lazy.Char8     as BS
import qualified Data.List.NonEmpty             as NE
import qualified Deb
import           Network.Socket
import           Network.Socket.ByteString.Lazy
import           System.Timeout                 (timeout)

serveOn :: ServiceName -> (Socket -> Chan BS.ByteString -> IO a) -> IO a
serveOn port server = do
  addr <- NE.head <$> getAddrInfo
          (Just defaultHints { addrFlags = [AI_PASSIVE], addrSocketType = Stream })
          Nothing (Just port)

  sock <- openSocket addr
  setSocketOption sock ReuseAddr 1
  bind sock $ addrAddress addr
  listen sock 1024
  putStrLn $ "Listening on " ++ show (addrAddress addr)

  chan <- newChan

  forever $ do
    (client, conAddr) <- accept sock
    putStrLn $ "New connection on " ++ show conAddr
    clientChan <- dupChan chan
    forkFinally (server client clientChan) (const $ gracefulClose client 1000
                                             >> putStrLn ("Connection close on " ++ show conAddr))

doChat :: String -> Socket -> Chan BS.ByteString -> IO ()
doChat username client chan = do
  writerThread <- forkIO $ forever $
    do
      msg <- readChan chan
      sendAll client msg
  reader >> killThread writerThread
  where
    reader = do
      input <- recv client 1024
      if BS.null input
        then return ()
        else
        case Deb.decodeW input of
          Just (Deb.Outgoing msg) -> writeChan chan (Deb.encodeW $ Deb.Incoming username msg) >> reader
          _ -> return ()
        -- writeChan chan input >> reader

askLogin :: Socket -> Chan BS.ByteString -> IO ()
askLogin client chan = do
  login <- timeout 10_000_000 $ recv client 1024
  case login of
    Just l ->
      case Deb.decodeW l of
        Just (Deb.LoginPrompt name) -> do
          sendAll client $ Deb.encodeW Deb.LoginOkay
          doChat name client chan
        _ -> do
          sendAll client $ Deb.encodeW Deb.LoginFail
    Nothing -> sendAll client $ Deb.encodeW Deb.LoginTimeout

main :: IO ()
main = serveOn "3000" askLogin
