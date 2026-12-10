-- | Differential tests of hyperdrive-quic's codecs against ngtcp2's
-- (docs/quic-design.md, "The codecs against ngtcp2"): frame payloads,
-- transport parameters and packet headers, well-formed, damaged and
-- random, each decoded by both. Where they disagree, the disagreement
-- must be one of the known differences, each explained in 'Known'.
--
--   scripts/differential-ngtcp2                         the tests
--   NGTCP2_SURVEY=100000 scripts/differential-ngtcp2    every kind of
--       disagreement in that many inputs of each codec, with how often
--       and an example, known or not; and in a tenth as many key update
--       scenarios at the connection ('ConnDiff')
module Main (main) where

import Control.Monad (forM_, replicateM)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (Down(..))
import ConnDiff
import Gen
import Hyperdrive.QUIC.Connection.Types (OutDatagram(..), OutPacket(..))
import Known
import SendScenario (serverDatagrams)
import Numeric (showHex)
import System.Environment (lookupEnv)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

main :: IO ()
main = do
  survey <- lookupEnv "NGTCP2_SURVEY"
  case survey of
    Just n -> do
      surveyOf "frames" (read n) payload compareFrames
      surveyOf "transport parameters" (read n) transportParameters compareTransportParameters
      surveyOf "headers" (read n) header compareHeaders
      surveyConn (read n `div` 10)
    Nothing -> defaultMain $ testGroup "hyperdrive-quic against ngtcp2"
      [ testProperty "frame payloads: agreed, or a known difference" (withMaxSuccess 20000 (agrees payload compareFrames))
      , testProperty "transport parameters: agreed, or a known difference"
          (withMaxSuccess 20000 (agrees transportParameters compareTransportParameters))
      , testProperty "packet headers: agreed, or a known difference" (withMaxSuccess 20000 (agrees header compareHeaders))
      , testProperty "what our connection core sends: ngtcp2 reads every header and frame as we meant"
          (withMaxSuccess 500 (forAll serverDatagrams sentAgrees))
      , testProperty "the comparison sees a difference: a frame ngtcp2 knows and we refuse (DATAGRAM)"
          (once (compareFrames (B.pack [0x30, 0x01]) =/= Agree))
      , testProperty "key update at the connection (part 6): the peer's update taken by both under generation 1"
          (once (ioProperty (plainUpdate <$> runScenario [Send True, Wait 30, Update, Send True, Wait 30, Send True])))
      , testProperty "key update at the connection (part 6): agreed, or a known difference"
          (withMaxSuccess 2000 (forAll scenario (\es -> ioProperty (connAgrees es <$> runScenario es))))
      ]

-- | Both take every packet, the last two under generation 1.
plainUpdate :: [Step] -> Property
plainUpdate steps = counterexample (show steps) $
  map (\s -> (stOurs s, stTheirs s)) steps
    === [ ((Just 0, Taken), (Just 0, Taken)), ((Just 1, Taken), (Just 1, Taken)), ((Just 1, Taken), (Just 1, Taken)) ]

connAgrees :: [Event] -> [Step] -> Property
connAgrees es steps = counterexample (show es) $ case compareScenario steps of
  ConnUnexplained k -> counterexample k False
  _ -> property True

surveyConn :: Int -> IO ()
surveyConn n = do
  scenarios <- generate (replicateM n scenario)
  results <- mapM (\es -> (\st -> (es, compareScenario st)) <$> runScenario es) scenarios
  let tally = M.fromListWith (\(a, _) (b, e) -> (a + b, e))
        [ (k, (1 :: Int, es)) | (es, v) <- results, Just k <- [key v] ]
      key v = case v of
        ConnAgree -> Nothing
        ConnKnown k -> Just ("known: " ++ k)
        ConnUnexplained k -> Just ("UNEXPLAINED: " ++ map (\c -> if c `elem` ['0' .. '9'] then '#' else c) k)
  putStrLn ("key update at the connection: " ++ show n ++ " scenarios, " ++ show (sum (map fst (M.elems tally))) ++ " disagreements")
  forM_ (sortOn (Down . fst . snd) (M.toList tally)) $ \(k, (count, example)) ->
    putStrLn ("  " ++ show count ++ "  " ++ k ++ "\n      e.g. " ++ show example)

-- | Every packet of the datagrams, as sealing would lay it out (a
-- stand-in tag after the payload): its header and its frames must read
-- the same in ngtcp2 as in our decoders, with no known difference.
sentAgrees :: [OutDatagram] -> Property
sentAgrees ds = conjoin
  [ counterexample (hex bytes) (compareHeaders bytes === Agree .&&. compareFrames (outPayload p) === Agree)
  | OutDatagram ps <- ds, p <- ps
  , let bytes = outHeader p <> outPayload p <> B.replicate 16 0 ]

agrees :: Gen ByteString -> (ByteString -> Verdict) -> Property
agrees gen cmp = forAllShow gen hex $ \bs -> case cmp bs of
  Agree -> property True
  Known _ -> property True
  Unexplained k -> counterexample k False

surveyOf :: String -> Int -> Gen ByteString -> (ByteString -> Verdict) -> IO ()
surveyOf name n gen cmp = do
  inputs <- generate (replicateM n (resize 30 gen))
  let tally = M.fromListWith (\(a, _) (b, e) -> (a + b, e))
        [ (k, (1 :: Int, bs)) | bs <- inputs, Just k <- [key (cmp bs)] ]
      key v = case v of
        Agree -> Nothing
        Known k -> Just ("known: " ++ k)
        Unexplained k -> Just ("UNEXPLAINED: " ++ k)
  putStrLn (name ++ ": " ++ show n ++ " inputs, " ++ show (sum (map fst (M.elems tally))) ++ " disagreements")
  forM_ (sortOn (Down . fst . snd) (M.toList tally)) $ \(k, (count, example)) ->
    putStrLn ("  " ++ show count ++ "  " ++ k ++ "\n      e.g. " ++ hex example)

hex :: ByteString -> String
hex = concatMap (\w -> (if w < 16 then "0" else "") ++ showHex w "") . B.unpack
