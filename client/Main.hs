module Main (main) where

import           Control.Concurrent             (Chan, MVar, ThreadId, dupChan,
                                                 forkIO, killThread, newChan,
                                                 newEmptyMVar, putMVar,
                                                 readChan, readMVar, writeChan)
import           Control.Exception              (AsyncException (ThreadKilled),
                                                 bracket, finally, throwIO)
import           Control.Monad                  (forever)
import qualified Data.List.NonEmpty             as NE
import qualified Deb
import           Network.Socket                 hiding (shutdown)
import           Network.Socket.ByteString.Lazy (recv, sendAll)
import           System.Console.ANSI            (clearFromCursorToLineEnd,
                                                 cursorBackward)
import           System.Environment             (getArgs)
import           System.IO                      (BufferMode (NoBuffering),
                                                 hFlush, hSetBuffering,
                                                 hSetEcho, stdin, stdout)

connectTo :: HostName -> ServiceName -> (Socket -> IO a) -> IO a
connectTo host port client = do
  addr <- NE.head <$> getAddrInfo
          (Just defaultHints { addrSocketType = Stream })
          (Just host)
          (Just port)
  bracket (openConnection addr) close client
  where
    openConnection addr = do
      sock <- openSocket addr
      connect sock $ addrAddress addr
      return sock

data UIEvent = MessageReceived String String
             | UserTyped Char

data UIState = UIState { shutdown :: Control.Concurrent.MVar (), userInput :: String }

clearPrompt :: UIState -> IO ()
clearPrompt state = do
  cursorBackward $ 2 + length (userInput state)
  clearFromCursorToLineEnd

drawPrompt :: UIState -> IO ()
drawPrompt state = do
  putStr "$ "
  putStr $ userInput state
  hFlush stdout

spawnChatInput :: Control.Concurrent.Chan UIEvent -> IO Control.Concurrent.ThreadId
spawnChatInput inputs =
  Control.Concurrent.forkIO $ forever $ do
    c <- getChar
    Control.Concurrent.writeChan inputs $ UserTyped c

spawnReceiver :: Socket -> Control.Concurrent.Chan UIEvent -> Control.Concurrent.MVar () -> IO Control.Concurrent.ThreadId
spawnReceiver conn receiver shutdown =
  Control.Concurrent.forkIO $ forever $ do
    input <- recv conn 1024
    case Deb.decodeW input of
      Just (Deb.Incoming user m) -> Control.Concurrent.writeChan receiver $ MessageReceived user m
      _ -> putStrLn "[ERR]: Server sent invalid data -- possibly shutdown" >> Control.Concurrent.putMVar shutdown () >> throwIO ThreadKilled

handleUI :: Socket -> Control.Concurrent.Chan UIEvent -> UIState -> IO ()
handleUI conn eventChan state = do
  event <- Control.Concurrent.readChan eventChan
  case event of
    MessageReceived user msg -> do
      clearPrompt state
      putStrLn $ user ++ ": " ++ msg
      drawPrompt state
      handleUI conn eventChan state

    UserTyped '\n' -> do
      sendAll conn $ Deb.encodeW $ Deb.Outgoing $ userInput state
      clearPrompt state
      let state' = state { userInput = "" }
      drawPrompt state'
      handleUI conn eventChan state'

    UserTyped c -> do
      let state' = state { userInput = userInput state ++ [c] }
      clearPrompt state'
      drawPrompt state'
      handleUI conn eventChan state'

clientChat :: Socket -> IO ()
clientChat conn = do
  hSetEcho stdin False

  shutdown <- Control.Concurrent.newEmptyMVar
  let initialState = UIState { shutdown = shutdown, userInput = "" }

  drawPrompt initialState

  eventChan <- Control.Concurrent.newChan

  inputTd <- spawnChatInput =<< Control.Concurrent.dupChan eventChan
  uiTd <- Control.Concurrent.forkIO $ handleUI conn eventChan initialState
  _ <- Control.Concurrent.dupChan eventChan >>= \chan -> spawnReceiver conn chan shutdown

  _ <- finally (Control.Concurrent.readMVar shutdown) (Control.Concurrent.killThread uiTd >> Control.Concurrent.killThread inputTd)

  return ()

clientRun :: Socket -> IO ()
clientRun conn = do
  hSetBuffering stdin NoBuffering
  putStrLn "Please enter your username: "
  name <- getLine
  sendAll conn $ Deb.encodeW $ Deb.LoginPrompt name
  status <- recv conn 1024
  case Deb.decodeW status of
    Just Deb.LoginOkay    -> clientChat conn
    Just Deb.LoginFail    -> putStrLn "Login failed"
    Just Deb.LoginTimeout -> putStrLn "Login timed out"
    Nothing               -> putStrLn "[ERR]: Bad server response"

main :: IO ()
main = getArgs >>=
       \case
         [host, port] -> connectTo host port clientRun
         _ -> putStrLn "Usage: deb-client <host> <port>"
