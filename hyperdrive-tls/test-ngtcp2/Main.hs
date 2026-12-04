-- | QUIC key derivation (cbits/hd_quic.c) against ngtcp2's, through its
-- OpenSSL crypto backend in a separate program (nix/ngtcp2-derive.c,
-- NGTCP2_DERIVE; docs/quic-design.md, "Key derivation against
-- ngtcp2"): for random secrets in each suite, the key, IV and
-- header-protection key, then each generation of key update ("quic
-- ku", RFC 9001 Section 6.1). RFC 9001 Appendix A checks AES-128-GCM
-- and ChaCha20-Poly1305; nothing else checks AES-256-GCM, or key update
-- with the AES suites.
--
--   scripts/differential-ngtcp2
module Main (main) where

import Control.Monad (replicateM)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (intToDigit)
import Data.Bits (shiftR, (.&.))
import Data.Maybe (fromJust)
import Hyperdrive.TLS.QUIC
import System.Environment (lookupEnv)
import System.IO (BufferMode(..), Handle, hFlush, hSetBuffering)
import System.Process (CreateProcess(..), StdStream(..), createProcess, proc)
import Test.QuickCheck hiding ((.&.))
import Test.QuickCheck.Monadic (monadicIO, run)
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

main :: IO ()
main = do
  helper <- maybe (fail "NGTCP2_DERIVE is not set: run scripts/differential-ngtcp2") pure =<< lookupEnv "NGTCP2_DERIVE"
  (Just toHelper, Just fromHelper, _, _) <- createProcess (proc helper []) { std_in = CreatePipe, std_out = CreatePipe }
  hSetBuffering toHelper LineBuffering
  let theirs = derivation toHelper fromHelper
  defaultMain $ testGroup "QUIC key derivation against ngtcp2"
    [ testProperty "RFC 9001 A.1's client Initial secret, through both" (once (rfcA1 theirs))
    , testProperty "key, IV, header-protection key and five key updates, every suite"
        (withMaxSuccess 3000 (prop_derivation theirs))
    ]

-- | ngtcp2's derivation: per generation the secret, key and IV, then the
-- header-protection key.
derivation :: Handle -> Handle -> Suite -> B.ByteString -> Int -> IO [B.ByteString]
derivation to from suite secret gens = do
  BC.hPutStrLn to (BC.pack (show (fromEnum suite) ++ " " ++ hex secret ++ " " ++ show gens))
  hFlush to
  BC.words <$> BC.hGetLine from

-- | Ours, in the same form.
ours :: Suite -> B.ByteString -> Int -> IO [B.ByteString]
ours suite secret gens = do
  k0 <- fromJust <$> newPacketKeys suite secret
  (_, _, hp) <- packetKeysExport suite k0
  let go k g
        | g > gens = pure []
        | otherwise = do
            s <- packetKeysSecret k
            (key, iv, _) <- packetKeysExport suite k
            next <- if g == gens then pure k else fromJust <$> nextPacketKeys k
            rest <- go next (g + 1)
            pure ([s, key, iv] ++ rest)
  gs <- go k0 0
  pure (map (BC.pack . hex) (gs ++ [hp]))

hex :: B.ByteString -> String
hex = concatMap (\w -> [intToDigit (fromIntegral (w `shiftR` 4)), intToDigit (fromIntegral (w .&. 15))]) . B.unpack

rfcA1 :: (Suite -> B.ByteString -> Int -> IO [B.ByteString]) -> Property
rfcA1 theirs = monadicIO $ do
  let secret = B.pack (unhex "c00cf151ca5be075ed0ebfb5c80323c42d6b7db67881289af4008f1f6c357aea")
  t <- run (theirs AES128GCM secret 0)
  o <- run (ours AES128GCM secret 0)
  pure $ t === o .&&. drop 1 t === map BC.pack
    ["1f369613dd76d5467730efcbe3b1a22d", "fa044b2f42a3fd3b46fb255c", "9f50449e04a0e810283a1e9933adedd2"]
  where
    unhex (a : b : r) = fromIntegral (16 * digit a + digit b) : unhex r
    unhex _ = []
    digit c = length (takeWhile (/= c) "0123456789abcdef")

prop_derivation :: (Suite -> B.ByteString -> Int -> IO [B.ByteString]) -> Property
prop_derivation theirs =
  forAll (elements [minBound .. maxBound]) $ \suite ->
  forAll (B.pack <$> replicateM (if suite == AES256GCM then 48 else 32) arbitrary) $ \secret ->
  forAll (choose (0, 5)) $ \gens -> monadicIO $ do
    t <- run (theirs suite secret gens)
    o <- run (ours suite secret gens)
    pure (counterexample (show suite) (o === t))
