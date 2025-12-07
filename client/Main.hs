module Main (main) where

import           Control.Concurrent             (dupChan, forkFinally, forkIO,
                                                 killThread, newChan,
                                                 newEmptyMVar, putMVar,
                                                 readChan, writeChan, MVar, tryTakeMVar, tryReadMVar, readMVar)
import           Control.Exception              (AsyncException (ThreadKilled),
                                                 bracket, throwIO)
import           Control.Monad                  (forever)
import qualified Data.List.NonEmpty             as NE
import qualified Deb
import           Network.Socket hiding (shutdown)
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

data UIState = UIState { shutdown :: MVar (), userInput :: String }

clearPrompt :: UIState -> IO ()
clearPrompt state = do
  cursorBackward $ 2 + length (userInput state)
  clearFromCursorToLineEnd

drawPrompt :: UIState -> IO ()
drawPrompt state = do
  putStr "$ "
  putStr $ userInput state
  hFlush stdout

clientChat :: Socket -> IO ()
clientChat conn = do
  hSetEcho stdin False
  shutdown <- newEmptyMVar
  let initialState = UIState { shutdown = shutdown, userInput = "" }
  drawPrompt initialState 

  eventChan <- newChan

  inputs <- dupChan eventChan
  inputTd <- forkIO $ forever $ do
    c <- getChar
    writeChan inputs $ UserTyped c

  uiTd <- forkIO $ handleUI eventChan initialState

  receiver <- dupChan eventChan
  _ <- forkFinally (forever $ do
                       input <- recv conn 1024
                       case Deb.decodeW input of
                         Just (Deb.Incoming user m) -> writeChan receiver $ MessageReceived user m
                         _ -> putStrLn "[ERR]: Server sent invalid data -- possibly shutdown" >> throwIO ThreadKilled)
       (const $ killThread inputTd >> killThread uiTd >> putMVar shutdown ())

  readMVar shutdown
  where
    handleUI eventChan state = do
      event <- readChan eventChan
      case event of
        MessageReceived user msg -> do
          clearPrompt state
          putStrLn $ user ++ ": " ++ msg
          drawPrompt state
          handleUI eventChan state
        UserTyped '\n' -> do
          sendAll conn $ Deb.encodeW $ Deb.Outgoing $ userInput state
          clearPrompt state
          let state' = state { userInput = "" }
          drawPrompt state'
          handleUI eventChan state'
        UserTyped c -> do
          let state' = state { userInput = userInput state ++ [c] }
          clearPrompt state'
          drawPrompt state'
          handleUI eventChan state'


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
