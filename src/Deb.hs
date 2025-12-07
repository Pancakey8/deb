module Deb (IncomingMessage (..), OutgoingMessage(..), LoginPrompt(..), LoginStatus(..), encodeW, decodeW) where

import qualified Data.ByteString.Lazy.Char8 as BS
import           Data.Serialize             (Serialize (..), decodeLazy,
                                             encodeLazy, getWord8, putWord8)
import           GHC.Generics               (Generic)

class Serialize a => DebProtocol a where
  encodeW :: a -> BS.ByteString
  encodeW = encodeLazy

  decodeW :: BS.ByteString -> Maybe a
  decodeW = either (const Nothing) Just . decodeLazy

newtype OutgoingMessage = Outgoing String
  deriving (Show, Serialize, Generic)

instance DebProtocol OutgoingMessage

data IncomingMessage = Incoming String String -- From, Message
  deriving (Show, Generic)

instance Serialize IncomingMessage where
  put (Incoming from msg) = do
    put from
    put msg

  get = do
    from <- get
    Incoming from <$> get

instance DebProtocol IncomingMessage

newtype LoginPrompt = LoginPrompt String
  deriving (Show, Serialize, Generic)

instance DebProtocol LoginPrompt

data LoginStatus = LoginOkay | LoginFail | LoginTimeout
  deriving (Show, Generic)

instance Serialize LoginStatus where
  put LoginOkay    = putWord8 0
  put LoginFail    = putWord8 1
  put LoginTimeout = putWord8 2

  get = getWord8 >>= \case
    0 -> pure LoginOkay
    1 -> pure LoginFail
    2 -> pure LoginTimeout
    _ -> fail "Invalid LoginStatus"

instance DebProtocol LoginStatus
