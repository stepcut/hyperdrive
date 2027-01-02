{-# LANGUAGE OverloadedStrings #-}
-- | The QIF corpus of QPACK's interop experiments
-- (github.com/qpackers/qifs): header lists of real sites, and their
-- encodings by several implementations. Its path comes from QIFS, which
-- the flake sets.
--
-- A file's name ends in the dynamic table's size, the streams that may
-- block, and whether sections are acknowledged at once. We decode the files
-- with a size of 0, and check that in the others just the sections that
-- use the table are refused.
--
-- The encodings are of drafts 3, 5 and 6, whose field sections are the
-- RFC's; draft 2's static table was another, so those are left out. So are 38
-- files, all with a table, that are not named after their list.
module CorpusTests (corpusTests) where

import Control.Monad (filterM, forM)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isDigit)
import Data.List (isInfixOf, sort, stripPrefix)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Hyperdrive.QPACK.Decode
import Hyperdrive.QPACK.Encode
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

type Fields = [(ByteString, ByteString)]

-- | The header lists of a .qif: a name, a tab and a value a line, an empty
-- line between lists, and comments.
qif :: ByteString -> [Fields]
qif = filter (not . null) . go [] . C.lines
  where
    go acc (l : ls)
      | B.null l = reverse acc : go [] ls
      | "#" `B.isPrefixOf` l = go acc ls
      | otherwise = let (n, v) = C.break (== '\t') l in go ((n, B.drop 1 v) : acc) ls
    go acc [] = [reverse acc]

-- | Blocks of a stream's number (8 octets), a length (4 octets) and that
-- many octets. Stream 0 is the encoder's; n has the nth list.
blocks :: ByteString -> Maybe [(Int, ByteString)]
blocks b
  | B.null b = Just []
  | B.length b < 12 || B.length rest < len = Nothing
  | otherwise = ((number (B.take 8 b), B.take len rest) :) <$> blocks (B.drop len rest)
  where
    len = number (B.take 4 (B.drop 8 b))
    rest = B.drop 12 b
    number = B.foldl' (\n o -> n * 256 + fromIntegral o) 0

data Encoded = Encoded
  { encodedPath :: String, encodedTable :: Int, encodedLists :: [Fields], encodedBlocks :: Maybe [(Int, ByteString)] }

-- "fb-req.out.256.100.1": the list's name and the table's size
nameOf :: String -> Maybe (String, Int)
nameOf f = case breakOn ".out." f of
  Just (name, settings) | (size@(_ : _), '.' : _) <- span isDigit settings -> Just (name, read size)
  _ -> Nothing
  where
    breakOn s x@(c : cs) | Just after' <- stripPrefix s x = Just ("", after')
                         | otherwise = (\(a, b) -> (c : a, b)) <$> breakOn s cs
    breakOn _ [] = Nothing

corpusTests :: IO TestTree
corpusTests = do
  root <- lookupEnv "QIFS" >>= maybe (fail "QIFS is not set: run the tests in `nix develop`") pure
  names <- filter (".qif" `isInfixOf`) . sort <$> listDirectory (root </> "qifs")
  lists <- M.fromList <$> forM names (\f -> (,) (take (length f - 4) f) . qif <$> B.readFile (root </> "qifs" </> f))
  encoded <- fmap concat $ forM ["qpack-03", "qpack-05", "qpack-06"] $ \draft -> do
    let dir = root </> "encoded" </> draft
    encoders <- filterM (doesDirectoryExist . (dir </>)) . sort =<< listDirectory dir
    fmap concat $ forM encoders $ \e -> do
      files <- sort <$> listDirectory (dir </> e)
      sequence [ Encoded (draft </> e </> f) size ls . blocks <$> B.readFile (dir </> e </> f)
               | f <- files, Just (name, size) <- [nameOf f], Just ls <- [M.lookup name lists] ]
  errors <- forM [1 .. 10 :: Int] $ \i -> (,) i . blocks <$> B.readFile (root </> "encoded/errors" </> ("err" ++ show i))
  let without = filter ((== 0) . encodedTable) encoded
      with = filter ((> 0) . encodedTable) encoded
      size name = sum (map (B.length . encodeSection) (M.findWithDefault [] name lists))
  pure $ testGroup "The QIF corpus"
    [ testProperty "it is all there" $ once $
        (M.size lists, length without, length with, all (isJust . encodedBlocks) encoded) === (7, 201, 972, True)
    , testProperty "every encoding without a dynamic table decodes to its lists" $ once $ conjoin
        [ counterexample (encodedPath e) $
            map (fmap (arranged e . decode)) (sections e) === zipWith (\i fs -> (i, arranged e (Right (Fields fs)))) [1 ..] (encodedLists e)
        | e <- without ]
    , testProperty "of the others, the sections that use the table are refused, and only those" $ once $
        let judged = [ (encodedPath e, i, b, arranged e (decode b), arranged e . Right . Fields <$> M.lookup i (M.fromList (zip [1 ..] (encodedLists e)))) | e <- with, (i, b) <- sections e ]
            right (_, _, b, outcome, list) = case outcome of
              Right (Fields _) -> Just outcome == list
              Left InsertCountNotZero -> B.take 1 b /= "\0"
              _ -> False
            accepted = length [ () | (_, _, _, Right _, _) <- judged ]
        in counterexample (show (take 3 (filter (not . right) judged))) (all right judged)
           .&&. counterexample (show (accepted, length judged)) (accepted > 1000 && accepted < length judged)
    , testProperty "our encoding decodes to the same lists" $ once $ conjoin
        [ decode (encodeSection fs) === Right (Fields fs) | ls <- M.elems lists, fs <- ls ]
    , testProperty "our encodings are no longer than any implementation's without a table" $ once $ conjoin
        [ counterexample (encodedPath e) (size name <= sum (map (B.length . snd) (sections e)))
        | e <- without, Just (name, _) <- [nameOf (last (splitPath' (encodedPath e)))] ]
      -- err11 and err12 are an encoder stream's. err9 and err10 are entries
      -- of the RFC's static table, 0 and 62
    , testProperty "its faulty sections" $ once $
        [ (i, map (decode . snd) <$> b) | (i, b) <- errors ]
          === [ (i, Just [o]) | (i, o) <- zip [1 ..]
                [ Left Truncated, Left Truncated, Left Truncated, Left BaseNegative, Left DynamicReference, Left Truncated, Left Truncated
                , Left Truncated, Right (Fields [(":authority", "")]), Right (Fields [("x-xss-protection", "1; mode=block")]) ] ]
    ]
  where
    decode = decodeSection maxBound maxBound
    -- h2o's encoder puts the pseudo-headers in an order of its own
    arranged e outcome = case outcome of
      Right (Fields fs) | "/h2o/" `isInfixOf` encodedPath e -> Right (Fields (sort fs))
      _ -> outcome
    sections e = maybe [] (filter ((/= 0) . fst)) (encodedBlocks e)
    splitPath' s = case break (== '/') s of
      (a, _ : rest) -> a : splitPath' rest
      (a, []) -> [a]
