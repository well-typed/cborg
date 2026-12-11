{-# LANGUAGE RankNTypes #-}
module Tests.Regress.FlatTerm
  ( testTree -- :: TestTree
  ) where

import           Data.Int

import           Test.Tasty
import           Test.Tasty.HUnit

import           Codec.CBOR.Encoding
import           Codec.CBOR.Decoding
import           Codec.CBOR.FlatTerm
import           Codec.CBOR.Read (deserialiseFromBytes)
import           Codec.CBOR.Write (toLazyByteString)

--------------------------------------------------------------------------------
-- Tests and properties

-- | Test an edge case in the FlatTerm implementation: when encoding a word
-- larger than @'maxBound' :: 'Int'@, we store it as an 'Integer', and
-- need to remember to handle this case when we decode.
largeWordTest :: Either String Word
largeWordTest = fromFlatTerm decodeWord $ toFlatTerm (encodeWord largeWord)

largeWord :: Word
largeWord = fromIntegral (maxBound :: Int) + 1

-- | Test an edge case in the FlatTerm implementation: when encoding an
-- Int64 that is less than @'minBound' :: 'Int'@, make sure we use an
-- 'Integer' to store the result, because sticking it into an 'Int'
-- will result in overflow otherwise.
smallInt64Test :: Either String Int64
smallInt64Test = fromFlatTerm decodeInt64 $ toFlatTerm (encodeInt64 smallInt64)

smallInt64 :: Int64
smallInt64 = fromIntegral (minBound :: Int) - 1

pow2 :: Num a => Int -> a
pow2 n = 2 ^ n

-- | Decoding via a 'FlatTerm' should agree with decoding the serialised bytes:
-- both should succeed with the same value, or both should fail.
--
-- This is used for issue #392, where out-of-range integers were silently
-- wrapped by 'fromFlatTerm' instead of being rejected. Since the tests compare
-- against the binary decoder, they are correct on both 32-bit and 64-bit
-- machines (on 32-bit machines, the 64-bit decoders such as 'decodeWord64' go
-- through separate code paths in 'fromFlatTerm').
agreesWithBinary :: (Eq a, Show a)
                 => (forall s. Decoder s a) -> Encoding -> Assertion
agreesWithBinary dec enc =
    assertEqual "FlatTerm result vs binary result" binary flat
  where
    binary = either (const Nothing) (Just . snd) $
               deserialiseFromBytes dec (toLazyByteString enc)
    flat   = either (const Nothing) Just $
               fromFlatTerm dec (toFlatTerm enc)

--------------------------------------------------------------------------------
-- TestTree API

testTree :: TestTree
testTree = testGroup "FlatTerm regressions"
  [ testCase "Decoding of large-ish words" (Right largeWord  @=? largeWordTest)
  , testCase "Encoding of Int64s on 32bit" (Right smallInt64 @=? smallInt64Test)
  , testGroup "issue #392"
      [ testGroup "out of range"
          [ testCase "decodeWord32"            $ agreesWithBinary decodeWord32            (encodeWord64  (pow2 32 + 5))
          , testCase "decodeWord32Canonical"   $ agreesWithBinary decodeWord32Canonical   (encodeWord64  (pow2 32 + 5))
          , testCase "decodeWord"              $ agreesWithBinary decodeWord              (encodeInteger (pow2 64 + 5))
          , testCase "decodeWordCanonical"     $ agreesWithBinary decodeWordCanonical     (encodeInteger (pow2 64 + 5))
          , testCase "decodeWord64"            $ agreesWithBinary decodeWord64            (encodeInteger (pow2 64 + 5))
          , testCase "decodeWord64Canonical"   $ agreesWithBinary decodeWord64Canonical   (encodeInteger (pow2 64 + 5))
          , testCase "decodeNegWord"           $ agreesWithBinary decodeNegWord           (encodeInteger (-pow2 64 - 6))
          , testCase "decodeNegWordCanonical"  $ agreesWithBinary decodeNegWordCanonical  (encodeInteger (-pow2 64 - 6))
          , testCase "decodeNegWord64"         $ agreesWithBinary decodeNegWord64         (encodeInteger (-pow2 64 - 6))
          , testCase "decodeNegWord64Canonical"$ agreesWithBinary decodeNegWord64Canonical (encodeInteger (-pow2 64 - 6))
          , testCase "decodeInt (-2^63-1)"     $ agreesWithBinary decodeInt               (encodeInteger (-pow2 63 - 1))
          , testCase "decodeInt (-2^64-2)"     $ agreesWithBinary decodeInt               (encodeInteger (-pow2 64 - 2))
          , testCase "decodeIntCanonical"      $ agreesWithBinary decodeIntCanonical      (encodeInteger (-pow2 63 - 1))
          , testCase "decodeInt64"             $ agreesWithBinary decodeInt64             (encodeInteger (-pow2 63 - 1))
          , testCase "decodeInt64Canonical"    $ agreesWithBinary decodeInt64Canonical    (encodeInteger (-pow2 63 - 1))
          ]
      , testGroup "in range"
          [ testCase "decodeWord32"            $ agreesWithBinary decodeWord32            (encodeWord64  (pow2 32 - 1))
          , testCase "decodeWord"              $ agreesWithBinary decodeWord              (encodeInteger (pow2 64 - 1))
          , testCase "decodeWord64"            $ agreesWithBinary decodeWord64            (encodeInteger (pow2 64 - 1))
          , testCase "decodeNegWord"           $ agreesWithBinary decodeNegWord           (encodeInteger (-pow2 64))
          , testCase "decodeNegWord64"         $ agreesWithBinary decodeNegWord64         (encodeInteger (-pow2 64))
          , testCase "decodeInt"               $ agreesWithBinary decodeInt               (encodeInteger (-pow2 63))
          , testCase "decodeInt64"             $ agreesWithBinary decodeInt64             (encodeInteger (-pow2 63))
          ]
        -- 'toFlatTerm' only produces 'TkInteger' outside of the 'Int' range,
        -- so this case can only be reached with a hand-built 'FlatTerm'
      , testCase "decodeIntCanonical on TkInteger" $
          Right 7 @=? fromFlatTerm decodeIntCanonical [Codec.CBOR.FlatTerm.TkInteger 7]
      ]
  ]
