-- | A binary encoding of Snuggle Protocol envelopes.
--
-- RFC 8842 gives frame codes and no layout, so the layout here is this
-- implementation's own:
--
-- > u16  length of sender name     (big endian)
-- > ...  sender name, UTF-8
-- > u16  length of receiver name
-- > ...  receiver name, UTF-8
-- > u8   frame code
-- > HUG_REQUEST, HUG_ACCEPT and HUG_COUNTEROFFER only:
-- > i32  x
-- > i32  y
-- > u32  duration in milliseconds
--
-- The RFC gives no code to HUG_REQUEST or EGRESS_WARNING. This module uses
-- 0x00 and 0x04. The author of the RFC accepted these codes as an erratum
-- on 2026-11-12; the text of the RFC does not have them yet.
module Snuggle.Wire
  ( encode
  , decode
  , wireCode
  , EncodeError (..)
  , DecodeError (..)
  ) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT (..))
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int32)
import Data.Text.Encoding qualified as TE
import Data.Word (Word16, Word32, Word8)
import Snuggle

-- | The code of a frame on the wire. It agrees with 'frameCode' where the
-- RFC gives one.
wireCode :: Frame -> Word8
wireCode = \case
  HugRequest _ -> 0x00
  HugAccept _ -> 0x01
  HugDecline -> 0x02
  HugCounteroffer _ -> 0x03
  EgressWarning -> 0x04

newtype EncodeError
  = -- | The name is longer than 65535 bytes of UTF-8.
    NameTooLong AgentId
  deriving (Eq, Show)

data DecodeError
  = -- | The input ended before the envelope did. More bytes can fix this.
    Truncated
  | UnknownFrame Word8
  | BadUtf8
  deriving (Eq, Show)

encode :: Envelope -> Either EncodeError ByteString
encode (Envelope sender receiver f) = do
  s <- name sender
  r <- name receiver
  pure (BL.toStrict (B.toLazyByteString (s <> r <> B.word8 (wireCode f) <> payload)))
  where
    name a@(AgentId text)
      | BS.length bytes > 0xFFFF = Left (NameTooLong a)
      | otherwise = Right (B.word16BE (fromIntegral (BS.length bytes)) <> B.byteString bytes)
      where
        bytes = TE.encodeUtf8 text
    payload = case f of
      HugRequest o -> offer o
      HugAccept o -> offer o
      HugCounteroffer o -> offer o
      _ -> mempty
    offer (Offer (x, y) d) = B.int32BE x <> B.int32BE y <> B.word32BE d

type Parser = StateT ByteString (Either DecodeError)

-- | Decode one envelope from the start of the input, and return the rest of
-- the input with it.
decode :: ByteString -> Either DecodeError (Envelope, ByteString)
decode = runStateT (Envelope <$> name <*> name <*> anyFrame)
  where
    name = do
      n <- word16
      bytes <- takeBytes (fromIntegral n)
      either (const (failWith BadUtf8)) (pure . AgentId) (TE.decodeUtf8' bytes)
    anyFrame =
      word8 >>= \case
        0x00 -> HugRequest <$> offer
        0x01 -> HugAccept <$> offer
        0x02 -> pure HugDecline
        0x03 -> HugCounteroffer <$> offer
        0x04 -> pure EgressWarning
        code -> failWith (UnknownFrame code)
    offer = (\x y d -> Offer (x, y) d) <$> int32 <*> int32 <*> word32

failWith :: DecodeError -> Parser a
failWith = lift . Left

takeBytes :: Int -> Parser ByteString
takeBytes n = StateT $ \input ->
  if BS.length input < n then Left Truncated else Right (BS.splitAt n input)

word8 :: Parser Word8
word8 = BS.head <$> takeBytes 1

word16 :: Parser Word16
word16 = BS.foldl' (\acc w -> acc `shiftL` 8 .|. fromIntegral w) 0 <$> takeBytes 2

word32 :: Parser Word32
word32 = BS.foldl' (\acc w -> acc `shiftL` 8 .|. fromIntegral w) 0 <$> takeBytes 4

int32 :: Parser Int32
int32 = fromIntegral <$> word32
