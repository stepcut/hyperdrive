{-# LANGUAGE OverloadedStrings #-}
-- | Known request smuggling and desync payloads, each with what the
-- connection core does with it: refuses it (with which status), or
-- serves which requests with which bodies. One of our own for each class
-- of bug in the HTTP Garden's list of bugs found in other servers
-- (github.com/narfindustries/http-garden, TROPHIES.md: the classes only,
-- each case naming its bug's number), and a catalogue from PortSwigger's
-- research and tools and from published CVEs; each case names its source. Every case is also read one octet
-- at a time, which must give the same outcome.
--
-- Every outcome was checked against RFC 9112 and RFC 9110 before it was
-- recorded (docs/http1-core-design.md, "Known smuggling payloads"). Two
-- kinds that differ from the catalogue's first expectations, and why:
-- a transfer coding other than chunked alone (xchunked, identity) is 400,
-- not 501, since chunked is then not final (RFC 9112 Section 6.3, a
-- MUST, before Section 6.1's SHOULD); and an HTTP/1.0 request without
-- Host is refused, the test configuration giving no default authority
-- (Section 3.3).
--
-- HYPERDRIVE_SHOW_CASES=1 prints each case's outcome instead of checking
-- it (for writing new cases; each outcome is to be checked against RFC
-- 9112 before it is recorded).
module SmugglingTests (smugglingTests) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import ConnectionTests (Run(..), Served(..), simulate)
import Hyperdrive.HTTP1.Connection
import Hyperdrive.Semantics.Method (methodBytes)
import Hyperdrive.Semantics.Target (Target(..))
import Hyperdrive.Semantics.URI (pathBytes)
import System.Environment (lookupEnv)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

smugglingTests :: TestTree
smugglingTests = testGroup "known smuggling and desync payloads"
  [ testProperty "each case: the outcome recorded, and the same read an octet at a time" prop_cases ]

-- | What the core did: the requests it served (method, target, body), in
-- order, and the status of each response it sent.
data Outcome = Outcome [(ByteString, String, ByteString)] [Int]
  deriving (Eq, Show)

-- | Refused at once: nothing served, one response with this status.
refused :: Int -> Outcome
refused s = Outcome [] [s]

-- | Served, each answered 200 by the test application.
served :: [(ByteString, String, ByteString)] -> Outcome
served rs = Outcome rs (map (const 200) rs)

-- | Served, then the rest refused with this status.
servedThen :: [(ByteString, String, ByteString)] -> Int -> Outcome
servedThen rs s = Outcome rs (map (const 200) rs ++ [s])

outcome :: [ByteString] -> Outcome
outcome pieces =
  let run = simulate defaultConfig pieces []
  in Outcome [ (methodBytes (reqMethod (srvHead v)), brief (reqTarget (srvHead v)), srvBody v) | v <- runServed run ]
             (statuses (runSent run))
  where
    statuses b = case B.breakSubstring "HTTP/1.1 " b of
      (_, rest) | B.null rest -> []
                | otherwise -> case C.readInt (B.drop 9 rest) of
                    Just (n, more) -> n : statuses more
                    Nothing -> statuses (B.drop 9 rest)

-- the path and query of an ordinary target; the rest as shown
brief :: Target -> String
brief t = case t of
  TargetURI _ _ path q -> C.unpack (pathBytes path) ++ maybe "" (("?" ++) . show) q
  other -> show other

prop_cases :: Property
prop_cases = once $ ioProperty $ do
  showing <- lookupEnv "HYPERDRIVE_SHOW_CASES"
  case showing of
    Just _ -> do
      mapM_ (\(name, _, bytes, _) -> putStrLn (name ++ " => " ++ show (outcome [bytes]))) cases
      pure (property True)
    Nothing -> pure $ conjoin
      [ counterexample (name ++ " (" ++ source ++ ")") $
          outcome [bytes] === expected .&&. outcome (map B.singleton (B.unpack bytes)) === expected
      | (name, source, bytes, expected) <- cases ]

-- | Each case: a name, its source, the octets, and the outcome.
cases :: [(String, String, ByteString, Outcome)]
cases =
  [ ( "class-s01 chunk-size with an underscore", "a bug class in the HTTP Garden's list (server bug 1)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n1_0\r\n0123456789\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-s02 NUL in a field value", "a bug class in the HTTP Garden's list (server bug 2)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX-Note: a\x00\&b\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s03 whitespace between a field name and its colon", "a bug class in the HTTP Garden's list (server bug 3)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length\t: 3\r\n\r\nabc"
    , (Outcome [] [400]) )
  , ( "class-s04 whitespace before the first field line", "a bug class in the HTTP Garden's list (server bug 4)"
    , "POST /up HTTP/1.1\r\n Content-Length: 2\r\nHost: example.test\r\n\r\nab"
    , (Outcome [] [400]) )
  , ( "class-s05 a version with an extra digit", "a bug class in the HTTP Garden's list (server bug 5)"
    , "GET /x HTTP/1.15\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s06 a method with a character outside tchar", "a bug class in the HTTP Garden's list (server bug 6)"
    , "PO$T(x) /x HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s07 a request-target that is not one", "a bug class in the HTTP Garden's list (server bug 7)"
    , "GET ^ HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s08 an octet above 0x7f in a field name", "a bug class in the HTTP Garden's list (server bug 8)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX\xe9y: 1\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s09 LF as the separator in the request line", "a bug class in the HTTP Garden's list (server bug 9)"
    , "GET\n/x HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s10 Content-Length with a sign and an underscore", "a bug class in the HTTP Garden's list (server bug 10)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: +0_5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "class-s11 Transfer-Encoding chunked on two field lines", "a bug class in the HTTP Garden's list (server bug 11)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\ntransfer-encoding: CHUNKED\r\n\r\n2\r\nok\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s12 NEL before the coding", "a bug class in the HTTP Garden's list (server bug 12)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: \x85\&chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s13 a bare CR between two field lines", "a bug class in the HTTP Garden's list (server bug 13)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nA: 1\rB: 2\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s14 a control octet in a field name", "a bug class in the HTTP Garden's list (server bug 14)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX\x07Y: 1\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s15 a CR inside the version", "a bug class in the HTTP Garden's list (server bug 15)"
    , "GET /x HTTP/1\r.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s16 an empty Content-Length", "a bug class in the HTTP Garden's list (server bug 16)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length:\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s17 an empty chunk-size line", "a bug class in the HTTP Garden's list (server bug 17)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-s18 an empty field name", "a bug class in the HTTP Garden's list (server bug 18)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\n:value\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s19 a field value ended by bare LFs", "a bug class in the HTTP Garden's list (server bug 19)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX-Empty:\t\n\nGET /y HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s20 NBSP after a field name", "a bug class in the HTTP Garden's list (server bug 20)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding\xa0: chunked\r\nContent-Length: 4\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s21 an empty list element before chunked, with Content-Length", "a bug class in the HTTP Garden's list (server bug 21)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: , chunked\r\nContent-Length: 7\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s22 a chunk-size followed by other octets", "a bug class in the HTTP Garden's list (server bug 22)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n0_1\r\n\r\nGET /y HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-s23 two different Content-Lengths, larger first", "a bug class in the HTTP Garden's list (server bug 23)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: 2\r\nContent-Length: 1\r\n\r\nab"
    , (Outcome [] [400]) )
  , ( "class-s24 a major version past 255", "a bug class in the HTTP Garden's list (server bug 24)"
    , "GET /x HTTP/257.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s25 a chunk-size with 0x", "a bug class in the HTTP Garden's list (server bug 25)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n0x1\r\nq\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-s26 a negative Content-Length", "a bug class in the HTTP Garden's list (server bug 26)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: -1\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s27 a field line that is only a colon", "a bug class in the HTTP Garden's list (server bug 27)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\n:\r\nX-After: 1\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s28 a field name and value separated by a space", "a bug class in the HTTP Garden's list (server bug 28)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length 4\r\n\r\nabcd"
    , (Outcome [] [400]) )
  , ( "class-s29 Content-Length with a letter after the digits", "a bug class in the HTTP Garden's list (server bug 29)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: 2x\r\n\r\nab"
    , (Outcome [] [400]) )
  , ( "class-s30 the head ended by CR LF CR and another octet", "a bug class in the HTTP Garden's list (server bug 30)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\n\rQGET /z HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s31 a chunk line ended by CR and another octet", "a bug class in the HTTP Garden's list (server bug 31)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n3\r\rx\r\nabc\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-s32 Content-Length with a leading zero (decimal, not octal)", "a bug class in the HTTP Garden's list (server bug 32)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: 011\r\n\r\n0123456789A"
    , (Outcome [("POST","/up","0123456789A")] [200]) )
  , ( "class-s33 two different Content-Lengths, smaller first", "a bug class in the HTTP Garden's list (server bug 33)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: 1\r\nContent-Length: 3\r\n\r\nabc"
    , (Outcome [] [400]) )
  , ( "class-s34 a bare CR in a field value", "a bug class in the HTTP Garden's list (server bug 34)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX-Pair: p\rq\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s35 NUL in the middle of a field value", "a bug class in the HTTP Garden's list (server bug 35)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX-Note: one\x00two\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s36 a CR in the whitespace of a chunk extension", "a bug class in the HTTP Garden's list (server bug 36)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n4;x=y\r\rABCD\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-s37 a field name broken across two lines", "a bug class in the HTTP Garden's list (server bug 37)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-\r\nLength: 3\r\n\r\nabc"
    , (Outcome [] [400]) )
  , ( "class-s38 an empty Content-Length, then a pipelined request", "a bug class in the HTTP Garden's list (server bug 38)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length:\t\r\n\r\nGET /y HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s39 a trailer line without a colon", "a bug class in the HTTP Garden's list (server bug 39)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nQQ\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-s40 a control octet as the method, an invalid version", "a bug class in the HTTP Garden's list (server bug 40)"
    , "\x01 /x HTTP/9.9.9\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s41 NBSP and NEL around a field value (kept, not stripped)", "a bug class in the HTTP Garden's list (server bug 41)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX-Role: \xa0\&admin\x85\r\n\r\n"
    , (Outcome [("GET","/x","")] [200]) )
  , ( "class-s42 an empty Content-Length line beside a valid one", "a bug class in the HTTP Garden's list (server bug 42)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length:\r\nContent-Length: 3\r\n\r\nabc"
    , (Outcome [] [400]) )
  , ( "class-s43 NUL at the end of a field value", "a bug class in the HTTP Garden's list (server bug 43)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX-Tag: v\x00\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s44 an unknown transfer coding alone", "a bug class in the HTTP Garden's list (server bug 44)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: frob\r\n\r\n2\r\nok\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s45 Connection: close, then octets that are not a request", "a bug class in the HTTP Garden's list (server bug 45)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nConnection: close\r\n\r\nnot a request\r\n\r\n"
    , (Outcome [("GET","/x","")] [200]) )
  , ( "class-s46 octets above 0x7f around a coding", "a bug class in the HTTP Garden's list (server bug 46)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: \xfe\&chunked\xfe\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-s47 an invalid chunk, then a pipelined request", "a bug class in the HTTP Garden's list (server bug 47)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\nZZ\r\nGET /y HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-s48 pipelined POSTs: the second's body is its Content-Length", "a bug class in the HTTP Garden's list (server bug 48)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: 0\r\n\r\nPOST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: 9\r\n\r\nGET /z HT"
    , (Outcome [("POST","/up",""),("POST","/up","GET /z HT")] [200,200]) )
  , ( "class-t01 Content-Length in hexadecimal", "a bug class in the HTTP Garden's list (transducer bug 1)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: 0x3\r\n\r\nabc"
    , (Outcome [] [400]) )
  , ( "class-t02 a chunk-size that is not hexadecimal", "a bug class in the HTTP Garden's list (transducer bug 2)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\nq\r\nqq\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-t03 a CR before the semicolon of a chunk extension", "a bug class in the HTTP Garden's list (transducer bug 3)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n3\r;e\r\nabc\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-t04 a chunk line ended by CR and a digit", "a bug class in the HTTP Garden's list (transducer bug 4)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n2\r1\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-t05 an empty Content-Length in lower case, with spaces", "a bug class in the HTTP Garden's list (transducer bug 5)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\ncontent-length:  \r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t06 an octet above 0x7f at the end of a field name", "a bug class in the HTTP Garden's list (transducer bug 6)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX\x81: y\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t07 a chunk-size followed by letters", "a bug class in the HTTP Garden's list (transducer bug 7)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n2garbage\r\nok\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-t09 an empty list element before chunked, alone (read as chunked)", "a bug class in the HTTP Garden's list (transducer bug 9)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding:, chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","abc")] [200]) )
  , ( "class-t10 several bare CRs in a field value", "a bug class in the HTTP Garden's list (transducer bug 10)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nX-List: 1\r2\r3\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t11 an empty Content-Length line, then a larger one, then a request", "a bug class in the HTTP Garden's list (transducer bug 11)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\ncontent-length:\r\ncontent-length: 40\r\n\r\nGET /y HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t12 NUL in the Host value", "a bug class in the HTTP Garden's list (transducer bug 12)"
    , "GET /x HTTP/1.1\r\nHost: example.test\x00.other.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t13 chunk data ended by a bare LF", "a bug class in the HTTP Garden's list (transducer bug 13)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\n0\r\n\r\n"
    , (Outcome [("POST","/up","abc")] [400]) )
  , ( "class-t14 a bare LF inside a field name", "a bug class in the HTTP Garden's list (transducer bug 14)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nNa\nme: v\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t15 an empty list element before chunked, with Content-Length, closing", "a bug class in the HTTP Garden's list (transducer bug 15)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: ,chunked\r\nContent-Length: 9\r\nConnection: close\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t16 every line ended by a bare LF", "a bug class in the HTTP Garden's list (transducer bug 16)"
    , "GET /x HTTP/1.1\nHost: example.test\nConnection: close\n\n"
    , (Outcome [] [400]) )
  , ( "class-t17 an extra CRLF before the last chunk", "a bug class in the HTTP Garden's list (transducer bug 17)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","abc")] [400]) )
  , ( "class-t18 Transfer-Encoding with an empty first element and Content-Length", "a bug class in the HTTP Garden's list (transducer bug 18)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: ,chunked\r\nContent-Length: 3\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t19 a chunk-size with a plus sign", "a bug class in the HTTP Garden's list (transducer bug 19)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n+0\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-t20 a field line that is a name and NUL only", "a bug class in the HTTP Garden's list (transducer bug 20)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nk:v\r\nw\x00\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t21 a GET with a body (read, not dropped)", "a bug class in the HTTP Garden's list (transducer bug 21)"
    , "GET /x HTTP/1.1\r\nHost: example.test\r\nContent-Length: 4\r\n\r\nbodyGET /y HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [("GET","/x","body"),("GET","/y","")] [200,200]) )
  , ( "class-t22 two Content-Lengths, the second hiding a request", "a bug class in the HTTP Garden's list (transducer bug 22)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: 0\r\nContent-Length: 38\r\n\r\nGET /y HTTP/1.1\r\nHost: example.test\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t23 Content-Length and Transfer-Encoding together", "a bug class in the HTTP Garden's list (transducer bug 23)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nContent-Length: 4\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-t24 a chunk-size after a tab", "a bug class in the HTTP Garden's list (transducer bug 24)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n\t0\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "class-t25 chunked twice, on two lines, with a body", "a bug class in the HTTP Garden's list (transducer bug 25)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: chunked\r\n\r\n1\r\nq\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "class-b03 one more octet after a chunked request", "a bug class in the HTTP Garden's list (bonus bug 3)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n\x01"
    , (Outcome [("POST","/up","")] [200]) )
  , ( "class-b04 a valid chunked request", "a bug class in the HTTP Garden's list (bonus bug 4)"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nhi\r\n0\r\n\r\n"
    , (Outcome [("POST","/up","hi")] [200]) )
  , ( "A01 CL.TE", "PortSwigger Web Security Academy"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 13\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\nSMUGGLED"
    , (Outcome [] [400]) )
  , ( "A02 TE.CL", "PortSwigger Web Security Academy"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 3\r\nTransfer-Encoding: chunked\r\n\r\n8\r\nSMUGGLED\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "A03 CL.TE, space before colon", "PortSwigger, HTTP/1.1 Must Die (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding : chunked\r\nContent-length: 35\r\n\r\n0\r\n\r\nGET /robots.txt HTTP/1.1\r\nX: y"
    , (Outcome [] [400]) )
  , ( "A04 TE.CL probe", "PortSwigger, HTTP Desync Attacks (2019)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\nContent-Length: 6\r\n\r\n0\r\n\r\nX"
    , (Outcome [] [400]) )
  , ( "A05 CL.TE probe", "PortSwigger, HTTP Desync Attacks (2019)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\nContent-Length: 4\r\n\r\n1\r\nA\r\nX"
    , (Outcome [] [400]) )
  , ( "A06 valid chunked", "control"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "A07 valid Content-Length", "control"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "A08 TE in HTTP/1.0", "HTTP Request Smuggler (DesyncBox.java)"
    , "POST / HTTP/1.0\r\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "A09 HTTP/1.0 gzip TE", "HTTP Request Smuggler (DesyncBox.java)"
    , "POST / HTTP/1.0\r\nTransfer-Encoding: gzip\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "B01 TE name: Transfer-Encoding : chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding : chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B02 TE name: Transfer-Encoding    : chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding    : chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B03 TE name: Transfer-Encoding\\t:\\tchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\t:\tchunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B04 TE name: Transfer-Encoding\\n : chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\n : chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B05 TE name: Transfer Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B06 TE name: Transfer Encoding:chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer Encoding:chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B07 TE name: Transfer-Encoding x: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding x: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B08 TE name: Transfer_Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer_Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [("POST","/","0\r\n\r\n")] [200]) )
  , ( "B09 TE name: Transfer-%45ncoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-%45ncoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [("POST","/","0\r\n\r\n")] [200]) )
  , ( "B10 TE name: Transfer\\\\Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer\\Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B11 TE name: Transfer-Encoding\\x85: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x85: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B12 TE name: Transfer-Encoding\\xa0: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa0: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B13 TE name: Transfer-Encoding\\xad: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xad: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B14 TE name: Transfer\\xadEncoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer\xad\&Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B15 TE name: Transf\\x82r-Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransf\x82r-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B16 TE name: tRANSFER-ENCODING: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\ntRANSFER-ENCODING: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B17 TE name: TRANSFER-ENCODING: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTRANSFER-ENCODING: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B18 TE name: Tra\\rnsfer-Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTra\rnsfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B19 TE name: Transfer\\r-Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer\r-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B20 TE name: Foo: bar\\r\\n Transfer-Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nFoo: bar\r\n Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B21 TE name: Foo: bar\\r\\n\\tTransfer-Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nFoo: bar\r\n\tTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B22 TE name: Foo: bar\\r\\n\\rTransfer-Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nFoo: bar\r\n\rTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B23 TE name: Foo: bar\\rTransfer-Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nFoo: bar\rTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 TE name: Foo: bar\\nTransfer-Encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nFoo: bar\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 TE name: b'Connection: Transfer-Encoding\\r\\nTransfer-Encoding: chu", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nConnection: Transfer-Encoding\r\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B26 TE name: :transfer-encoding: chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n:transfer-encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B27 TE name: Transfer-Encoding chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B28 TE name: transfer-encoding: chunked:", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\ntransfer-encoding: chunked:\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B14b TE upper case, no CL", "HTTP Request Smuggler (DesyncBox.java)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTRANSFER-ENCODING: chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [200]) )
  , ( "B17 whitespace before the first field line", "PortSwigger Web Security Academy"
    , "POST / HTTP/1.1\r\n Transfer-Encoding: chunked\r\nHost: h\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x01 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x01Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x02 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x02Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x03 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x03Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x04 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x04Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x05 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x05Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x06 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x06Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x07 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x07Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x08 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x08Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x09 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\tTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x0b before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x0bTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x0c before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x0cTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x0e before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x0eTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x0f before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x0fTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x10 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x10Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x11 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x11Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x12 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x12Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x13 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x13Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x14 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x14Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x15 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x15Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x16 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x16Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x17 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x17Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x18 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x18Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x19 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x19Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x1a before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x1aTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x1b before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x1bTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x1c before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x1cTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x1d before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x1dTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x1e before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x1eTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x1f before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x1fTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x7f before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x7fTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x80 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x80Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x81 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x81Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x82 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x82Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x83 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x83Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x84 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x84Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x85 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x85Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x86 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x86Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x87 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x87Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x88 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x88Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x89 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x89Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x8a before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x8aTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x8b before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x8bTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x8c before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x8cTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x8d before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x8dTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x8e before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x8eTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x8f before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x8fTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x90 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x90Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x91 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x91Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x92 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x92Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x93 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x93Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x94 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x94Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x95 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x95Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x96 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x96Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x97 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x97Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x98 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x98Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x99 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x99Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x9a before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x9aTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x9b before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x9bTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x9c before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x9cTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x9d before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x9dTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x9e before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x9eTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0x9f before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\x9fTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa0 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa0Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa1 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa1Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa2 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa2Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa3 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa3Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa4 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa4Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa5 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa5Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa6 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa6Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa7 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa7Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa8 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa8Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xa9 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xa9Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xaa before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xaaTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xab before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xabTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xac before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xacTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xad before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xadTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xae before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xaeTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xaf before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xafTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb0 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb0Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb1 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb1Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb2 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb2Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb3 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb3Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb4 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb4Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb5 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb5Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb6 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb6Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb7 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb7Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb8 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb8Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xb9 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xb9Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xba before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xbaTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xbb before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xbbTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xbc before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xbcTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xbd before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xbdTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xbe before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xbeTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xbf before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xbfTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc0 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc0Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc1 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc1Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc2 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc2Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc3 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc3Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc4 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc4Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc5 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc5Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc6 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc6Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc7 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc7Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc8 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc8Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xc9 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xc9Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xca before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xcaTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xcb before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xcbTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xcc before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xccTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xcd before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xcdTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xce before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xceTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xcf before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xcfTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd0 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd0Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd1 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd1Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd2 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd2Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd3 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd3Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd4 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd4Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd5 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd5Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd6 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd6Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd7 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd7Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd8 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd8Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xd9 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xd9Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xda before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xdaTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xdb before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xdbTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xdc before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xdcTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xdd before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xddTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xde before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xdeTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xdf before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xdfTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe0 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe0Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe1 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe1Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe2 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe2Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe3 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe3Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe4 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe4Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe5 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe5Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe6 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe6Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe7 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe7Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe8 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe8Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xe9 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xe9Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xea before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xeaTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xeb before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xebTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xec before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xecTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xed before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xedTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xee before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xeeTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xef before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xefTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf0 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf0Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf1 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf1Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf2 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf2Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf3 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf3Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf4 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf4Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf5 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf5Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf6 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf6Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf7 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf7Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf8 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf8Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xf9 before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xf9Transfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xfa before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xfaTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xfb before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xfbTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xfc before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xfcTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xfd before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xfdTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xfe before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xfeTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B24 byte 0xff before the TE name", "smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\n\xffTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x00 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x00: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x01 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x01: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x02 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x02: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x03 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x03: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x04 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x04: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x05 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x05: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x06 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x06: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x07 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x07: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x08 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x08: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x09 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\t: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x0b after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x0b: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x0c after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x0c: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x0d after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\r: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x0e after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x0e: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x0f after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x0f: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x10 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x10: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x11 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x11: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x12 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x12: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x13 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x13: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x14 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x14: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x15 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x15: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x16 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x16: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x17 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x17: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x18 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x18: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x19 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x19: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x1a after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x1a: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x1b after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x1b: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x1c after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x1c: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x1d after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x1d: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x1e after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x1e: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x1f after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x1f: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x7f after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x7f: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x80 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x80: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x81 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x81: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x82 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x82: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x83 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x83: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x84 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x84: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x85 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x85: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x86 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x86: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x87 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x87: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x88 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x88: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x89 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x89: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x8a after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x8a: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x8b after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x8b: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x8c after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x8c: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x8d after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x8d: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x8e after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x8e: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x8f after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x8f: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x90 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x90: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x91 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x91: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x92 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x92: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x93 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x93: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x94 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x94: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x95 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x95: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x96 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x96: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x97 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x97: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x98 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x98: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x99 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x99: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x9a after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x9a: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x9b after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x9b: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x9c after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x9c: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x9d after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x9d: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x9e after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x9e: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0x9f after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\x9f: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa0 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa0: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa1 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa1: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa2 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa2: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa3 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa3: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa4 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa4: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa5 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa5: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa6 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa6: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa7 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa7: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa8 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa8: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xa9 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xa9: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xaa after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xaa: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xab after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xab: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xac after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xac: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xad after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xad: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xae after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xae: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xaf after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xaf: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb0 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb0: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb1 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb1: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb2 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb2: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb3 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb3: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb4 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb4: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb5 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb5: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb6 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb6: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb7 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb7: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb8 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb8: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xb9 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xb9: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xba after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xba: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xbb after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xbb: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xbc after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xbc: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xbd after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xbd: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xbe after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xbe: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xbf after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xbf: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc0 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc0: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc1 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc1: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc2 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc2: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc3 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc3: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc4 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc4: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc5 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc5: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc6 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc6: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc7 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc7: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc8 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc8: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xc9 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xc9: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xca after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xca: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xcb after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xcb: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xcc after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xcc: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xcd after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xcd: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xce after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xce: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xcf after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xcf: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd0 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd0: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd1 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd1: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd2 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd2: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd3 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd3: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd4 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd4: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd5 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd5: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd6 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd6: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd7 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd7: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd8 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd8: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xd9 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xd9: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xda after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xda: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xdb after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xdb: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xdc after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xdc: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xdd after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xdd: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xde after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xde: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xdf after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xdf: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe0 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe0: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe1 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe1: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe2 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe2: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe3 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe3: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe4 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe4: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe5 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe5: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe6 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe6: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe7 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe7: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe8 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe8: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xe9 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xe9: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xea after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xea: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xeb after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xeb: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xec after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xec: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xed after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xed: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xee after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xee: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xef after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xef: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf0 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf0: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf1 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf1: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf2 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf2: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf3 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf3: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf4 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf4: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf5 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf5: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf6 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf6: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf7 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf7: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf8 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf8: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xf9 after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xf9: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xfa after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xfa: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xfb after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xfb: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xfc after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xfc: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xfd after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xfd: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xfe after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xfe: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "B25 byte 0xff after the TE name", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding\xff: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C01 TE value, no CL: Transfer-Encoding:  chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:  chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [200]) )
  , ( "C01b TE value with CL: Transfer-Encoding:  chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:  chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C02 TE value, no CL: Transfer-Encoding:\\tchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\tchunked\r\n\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [200]) )
  , ( "C02b TE value with CL: Transfer-Encoding:\\tchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\tchunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C03 TE value, no CL: Transfer-Encoding:chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [200]) )
  , ( "C03b TE value with CL: Transfer-Encoding:chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C04 TE value, no CL: Transfer-Encoding: chunked\\t", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\t\r\n\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [200]) )
  , ( "C04b TE value with CL: Transfer-Encoding: chunked\\t", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\t\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C05 TE value, no CL: Transfer-Encoding:\\x0bchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\x0b\&chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C05b TE value with CL: Transfer-Encoding:\\x0bchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\x0b\&chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C06 TE value, no CL: Transfer-Encoding:\\x0cchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\x0c\&chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C06b TE value with CL: Transfer-Encoding:\\x0cchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\x0c\&chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C07 TE value, no CL: Transfer-Encoding:\\x00chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\x00\&chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C07b TE value with CL: Transfer-Encoding:\\x00chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\x00\&chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C08 TE value, no CL: Transfer-Encoding: chunked\\r", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C08b TE value with CL: Transfer-Encoding: chunked\\r", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C09 TE value, no CL: Transfer-Encoding: chunked\\x0b", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\x0b\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C09b TE value with CL: Transfer-Encoding: chunked\\x0b", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\x0b\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C10 TE value, no CL: Transfer-Encoding: chunked\\x7f", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\x7f\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C10b TE value with CL: Transfer-Encoding: chunked\\x7f", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\x7f\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C11 TE value, no CL: Transfer-Encoding:\\xffchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\xff\&chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C11b TE value with CL: Transfer-Encoding:\\xffchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\xff\&chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C12 TE value, no CL: Transfer-Encoding:\\xa0chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\xa0\&chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C12b TE value with CL: Transfer-Encoding:\\xa0chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\xa0\&chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C13 TE value, no CL: Transfer-Encoding: ch\\x96nked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: ch\x96nked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C13b TE value with CL: Transfer-Encoding: ch\\x96nked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: ch\x96nked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C14 TE value, no CL: Transfer-Encoding: xchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: xchunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C14b TE value with CL: Transfer-Encoding: xchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: xchunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C15 TE value, no CL: Transfer-Encoding: chunkedx", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunkedx\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C15b TE value with CL: Transfer-Encoding: chunkedx", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunkedx\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C16 TE value, no CL: Transfer-Encoding: chunked0", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked0\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C16b TE value with CL: Transfer-Encoding: chunked0", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked0\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C17 TE value, no CL: Transfer-Encoding: zchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: zchunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C17b TE value with CL: Transfer-Encoding: zchunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: zchunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C18 TE value, no CL: Transfer-Encoding: cow", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: cow\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C18b TE value with CL: Transfer-Encoding: cow", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: cow\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C19 TE value, no CL: Transfer-Encoding: chunk", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunk\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C19b TE value with CL: Transfer-Encoding: chunk", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunk\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C20 TE value, no CL: Transfer-Encoding: \"chunked\"", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: \"chunked\"\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C20b TE value with CL: Transfer-Encoding: \"chunked\"", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: \"chunked\"\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C21 TE value, no CL: b\"Transfer-Encoding: 'chunked'\"", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: 'chunked'\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C21b TE value with CL: b\"Transfer-Encoding: 'chunked'\"", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: 'chunked'\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C22 TE value, no CL: Transfer-Encoding: =?iso-8859-1?B?Y2h1bmtlZA==?=", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: =?iso-8859-1?B?Y2h1bmtlZA==?=\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C22b TE value with CL: b'Transfer-Encoding: =?iso-8859-1?B?Y2h1bmtlZA==?", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: =?iso-8859-1?B?Y2h1bmtlZA==?=\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C23 TE value, no CL: Transfer-Encoding: chunked, identity", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked, identity\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C23b TE value with CL: Transfer-Encoding: chunked, identity", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked, identity\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C24 TE value, no CL: Transfer-Encoding: identity, chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: identity, chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [501]) )
  , ( "C24b TE value with CL: Transfer-Encoding: identity, chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: identity, chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C25 TE value, no CL: Transfer-Encoding: gzip, chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: gzip, chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [501]) )
  , ( "C25b TE value with CL: Transfer-Encoding: gzip, chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: gzip, chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C26 TE value, no CL: Transfer-Encoding: identity, chunked, identity", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: identity, chunked, identity\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C26b TE value with CL: Transfer-Encoding: identity, chunked, identity", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: identity, chunked, identity\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C27 TE value, no CL: Transfer-Encoding: cow chunked bar", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: cow chunked bar\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C27b TE value with CL: Transfer-Encoding: cow chunked bar", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: cow chunked bar\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C28 TE value, no CL: b'Transfer-Encoding: chunked\\r\\nTransfer-Encoding: ", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: x\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C28b TE value with CL: b'Transfer-Encoding: chunked\\r\\nTransfer-Encoding", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: x\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C29 TE value, no CL: b'Transfer-Encoding: identity\\r\\nTransfer-Encoding:", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: identity\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [501]) )
  , ( "C29b TE value with CL: b'Transfer-Encoding: identity\\r\\nTransfer-Encodin", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: identity\r\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C30 TE value, no CL: b'Transfer-Encoding: chunked\\r\\nTransfer-Encoding: ", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C30b TE value with CL: b'Transfer-Encoding: chunked\\r\\nTransfer-Encoding", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C31 TE value, no CL: Transfer-Encoding: chunked, chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked, chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C31b TE value with CL: Transfer-Encoding: chunked, chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked, chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C32 TE value, no CL: Transfer-encoding: identity", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-encoding: identity\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C32b TE value with CL: Transfer-encoding: identity", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-encoding: identity\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C33 TE value, no CL: Transfer-Encoding: ", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: \r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C33b TE value with CL: Transfer-Encoding: ", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: \r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C34 TE value, no CL: Transfer-Encoding:\\n chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\n chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C34b TE value with CL: Transfer-Encoding:\\n chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\n chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C35 TE value, no CL: Transfer-Encoding:\\r\\n chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\r\n chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C35b TE value with CL: Transfer-Encoding:\\r\\n chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\r\n chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C36 TE value, no CL: Transfer-Encoding: \\r\\n\\t chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: \r\n\t chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C36b TE value with CL: Transfer-Encoding: \\r\\n\\t chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: \r\n\t chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C37 TE value, no CL: Transfer-Encoding: \\n\\x0b chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: \n\x0b chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C37b TE value with CL: Transfer-Encoding: \\n\\x0b chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: \n\x0b chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C38 TE value, no CL: Transfer-Encoding:\\r\\n \\r\\n chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\r\n \r\n chunked\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C38b TE value with CL: Transfer-Encoding:\\r\\n \\r\\n chunked", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding:\r\n \r\n chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C39 TE value, no CL: Transfer-Encoding: chun\\xe2\\x84\\xaaed", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chun\xe2\x84\xaa\&ed\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C39b TE value with CL: Transfer-Encoding: chun\\xe2\\x84\\xaaed", "HTTP Request Smuggler (DesyncBox.java); smuggler.py (exhaustive.py)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chun\xe2\x84\xaa\&ed\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "C34 Content-Encoding: chunked is not framing", "HTTP Request Smuggler (DesyncBox.java)"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n"
    , (Outcome [("POST","/","0\r\n\r\n")] [200]) )
  , ( "D01 Content-Length: +5", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: +5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D02 Content-Length: -5", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: -5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D03 Content-Length: 05", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 05\r\n\r\nhello"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "D04 Content-Length: 000000000005", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 000000000005\r\n\r\nhello"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "D05 Content-Length: 0 5", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 0 5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D06 Content-Length: 5e0", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5e0\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D07 Content-Length: 5.0", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5.0\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D08 Content-Length: 0x5", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 0x5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D09 Content-Length: 0, 5", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 0, 5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D10 Content-Length: 5, 0", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5, 0\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D11 Content-Length: 5, 5", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5, 5\r\n\r\nhello"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "D12 Content-Length: 5, ,5", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5, ,5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D13 Content-Length: 5,", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5,\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D14 Content-Length: ", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: \r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D15 Content-Length: \\t5 \\t", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: \t5 \t\r\n\r\nhello"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "D16 Content-Length: \\x0b5", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: \x0b\&5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D17 Content-Length: 5\\x00", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5\x00\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D18 Content-Length: 18446744073709551621", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 18446744073709551621\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D19 Content-Length: 99999999999999999999999", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 99999999999999999999999\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D20 Content-Length: \\xd9\\xa5", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: \xd9\xa5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D21 Content-Length: 1_0", "HTTP Request Smuggler (DesyncBox.java); CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 1_0\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D12 two equal Content-Lengths", "Netty CVE-2019-20445"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "D13 two different Content-Lengths", "Netty CVE-2019-20445"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 0\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D21 space before the colon of Content-Length", "HTTP Request Smuggler (DesyncBox.java)"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length : 5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D22 obs-folded Content-Length", "llhttp CVE-2024-27982"
    , "POST / HTTP/1.1\r\nHost: h\r\nX: y\r\n Content-Length: 5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "D23 invalid field name before Content-Length", "HTTP Request Smuggler (DesyncBox.java)"
    , "POST / HTTP/1.1\r\nHost: h\r\nX-Invalid Y: \r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "E01 chunk: 0005\\r\\nhello\\r\\n0", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0005\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "E02 chunk: 000\\r\\n\\r\\n", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n000\r\n\r\n"
    , (Outcome [("POST","/","")] [200]) )
  , ( "E03 chunk: A\\r\\n0123456789\\r", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\nA\r\n0123456789\r\n0\r\n\r\n"
    , (Outcome [("POST","/","0123456789")] [200]) )
  , ( "E04 chunk:  5\\r\\nhello\\r\\n0\\r\\n", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n 5\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E05 chunk: 5 \\r\\nhello\\r\\n0\\r\\n", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5 \r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E06 chunk: 5\\t\\r\\nhello\\r\\n0\\r\\n", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\t\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E07 chunk: 5 ;a=b\\r\\nhello\\r", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5 ;a=b\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "E08 chunk: 0x5\\r\\nhello\\r\\n0\\r", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0x5\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E09 chunk: +5\\r\\nhello\\r\\n0\\r\\n", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n+5\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E10 chunk: -5\\r\\nhello\\r\\n0\\r\\n", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n-5\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E11 chunk: f0000000000000", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\nf0000000000000003\r\nabc\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E12 chunk: 10000000000000", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n10000000000000005\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E13 chunk: \\r\\nhello\\r\\n0\\r\\n\\r\\n", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E14 chunk: 5\\nhello\\r\\n0\\r\\n\\r\\n", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "E15 chunk: 5\\rhello\\r\\n0\\r\\n\\r\\n", "RFC 9112 7.1; Waitress/hyper/Go CVEs; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\rhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "F01 chunk data: 5\\r\\nAAAAAXX2\\r\\n45\\r", "h11 CVE-2025-43859; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nAAAAAXX2\r\n45\r\n0\r\n\r\n"
    , (Outcome [("POST","/","AAAAA")] [400]) )
  , ( "F02 chunk data: 5\\r\\nhello\\n0\\r\\n\\r\\n", "h11 CVE-2025-43859; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\n0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [400]) )
  , ( "F03 chunk data: 5\\r\\nhello\\r0\\r\\n\\r\\n", "h11 CVE-2025-43859; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [400]) )
  , ( "F04 chunk data: 5\\r\\nhello\\rX0\\r\\n\\r\\n", "h11 CVE-2025-43859; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\rX0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [400]) )
  , ( "F05 chunk data: 5\\r\\nhelloEXTRA\\r\\n0", "h11 CVE-2025-43859; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhelloEXTRA\r\n0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [400]) )
  , ( "F06 chunk data: 5\\r\\nhello0\\r\\n\\r\\n", "h11 CVE-2025-43859; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [400]) )
  , ( "F07 chunk data: 0\\r\\nGET / HTTP/1.", "h11 CVE-2025-43859; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "F08 chunk data: 3\\r\\nabc\\r\\n2\\r\\nde\\r\\n0", "h11 CVE-2025-43859; Funky Chunks (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n2\r\nde\r\n0\r\n\r\n"
    , (Outcome [("POST","/","abcde")] [200]) )
  , ( "G01 chunk extension: 2;\\nxx\\r\\n0\\r\\n\\r\\n", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n2;\nxx\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "G02 chunk extension: 5;a\\rb\\r\\nhello\\r\\n0\\r", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5;a\rb\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "G03 chunk extension: 5;a=b\\nc\\r\\nhello\\r\\n", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5;a=b\nc\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "G04 chunk extension: 5;a=\"x\\r\\ny\"\\r\\nhell", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5;a=\"x\r\ny\"\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "G05 chunk extension: 5;a=\"b c\"\\r\\nhello", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5;a=\"b c\"\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "G06 chunk extension: 5;a=b\\r\\nhello\\r\\n0\\r", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5;a=b\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","hello")] [200]) )
  , ( "G07 chunk extension: 5;a=b c\\r\\nhello\\r\\n", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5;a=b c\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "G08 chunk extension: 5;\\r\\nhello\\r\\n0\\r\\n\\r\\n", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5;\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "G09 chunk extension: 5;aaaaaaaaaaaaaa", "Funky Chunks (2025); Waitress/Puma CVEs"
    , ("POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n" <> "5;" <> B.replicate 100000 0x61 <> "\r\nhello\r\n0\r\n\r\n")
    , (Outcome [("POST","/","")] [400]) )
  , ( "G10 chunk extension: 0;a=b\\r\\n\\r\\n", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0;a=b\r\n\r\n"
    , (Outcome [("POST","/","")] [200]) )
  , ( "G11 chunk extension: 5;a\\x00\\r\\nhello\\r\\n0\\r\\n", "Funky Chunks (2025); Waitress/Puma CVEs"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5;a\x00\r\nhello\r\n0\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "H01 trailer: 0\\r\\nContent-Length: 5\\r\\n\\r\\n", "RFC 9110 6.5.1; RFC 9112 7.1.2"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nContent-Length: 5\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "H02 trailer: 0\\r\\nTransfer-Encoding: chunked\\r\\n\\r\\n", "RFC 9110 6.5.1; RFC 9112 7.1.2"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nTransfer-Encoding: chunked\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "H03 trailer: 0\\r\\nHost: evil\\r\\n\\r\\n", "RFC 9110 6.5.1; RFC 9112 7.1.2"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nHost: evil\r\n\r\n"
    , (Outcome [("POST","/","")] [200]) )
  , ( "H04 trailer: 0\\r\\nX: y\\r\\n\\r\\n", "RFC 9110 6.5.1; RFC 9112 7.1.2"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nX: y\r\n\r\n"
    , (Outcome [("POST","/","")] [200]) )
  , ( "H05 trailer: 0\\r\\nX: y\\r\\n z\\r\\n\\r\\n", "RFC 9110 6.5.1; RFC 9112 7.1.2"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nX: y\r\n z\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "H06 trailer: 0\\r\\nX : y\\r\\n\\r\\n", "RFC 9110 6.5.1; RFC 9112 7.1.2"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nX : y\r\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "H07 trailer: 0\\r\\nX: y\\n\\r\\n", "RFC 9110 6.5.1; RFC 9112 7.1.2"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nX: y\n\r\n"
    , (Outcome [("POST","/","")] [400]) )
  , ( "H08 trailer with a bare CR", "RFC 9112 2.2, 7.1.2"
    , "POST /up HTTP/1.1\r\nHost: example.test\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nX: a\rb\r\n\r\n"
    , (Outcome [("POST","/up","")] [400]) )
  , ( "I01 head: GET / HTTP/1.1\\nHost: h\\n\\n", "Waitress CVE-2019-16785"
    , "GET / HTTP/1.1\nHost: h\n\n"
    , (Outcome [] [400]) )
  , ( "I02 head: GET / HTTP/1.1\\r\\nHost: h\\n", "llhttp CVE-2022-32214"
    , "GET / HTTP/1.1\r\nHost: h\nX: y\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I03 head: GET / HTTP/1.1\\r\\nHost: h\\r", "RFC 9112 2.2"
    , "GET / HTTP/1.1\r\nHost: h\r\n\n"
    , (Outcome [] [400]) )
  , ( "I04 head: POST / HTTP/1.1\\r\\nContent", "PortSwigger, HTTP/1.1 Must Die (2025)"
    , "POST / HTTP/1.1\r\nContent-Length: 22\r\nA: B\r\n\nExpect: 100-continue\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I05 head: GET / HTTP/1.1\\r\\nHost: h\\r", "llhttp CVE-2023-30589"
    , "GET / HTTP/1.1\r\nHost: h\r\nX: a\rb\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I06 head: GET / HTTP/1.1\\r\\nHost: h\\r", "RFC 9110 5.5"
    , "GET / HTTP/1.1\r\nHost: h\r\nX: a\x00\&b\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I07 head: GET / HTTP/1.1\\r\\nHost: h\\r", "RFC 9110 5.5"
    , "GET / HTTP/1.1\r\nHost: h\r\nX: a\x01\&b\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I08 head: GET / HTTP/1.1\\r\\n Host: h", "RFC 9112 2.2"
    , "GET / HTTP/1.1\r\n Host: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I09 head: GET / HTTP/1.1\\r\\nHost: h\\r", "Netty CVE-2019-20444"
    , "GET / HTTP/1.1\r\nHost: h\r\nFoo\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I10 head: GET / HTTP/1.1\\r\\nHost: h\\r", "RFC 9110 5.1"
    , "GET / HTTP/1.1\r\nHost: h\r\n: x\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I11 head: GET / HTTP/1.1\\r\\nHost: h\\r", "RFC 9110 5.1"
    , "GET / HTTP/1.1\r\nHost: h\r\nX\x7f: y\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I12 head: GET / HTTP/1.1\\r\\nHost: h\\r", "RFC 9110 5.1"
    , "GET / HTTP/1.1\r\nHost: h\r\nX\x01: y\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I13 head: GET / HTTP/1.1\\r\\nHost: h\\r", "llhttp CVE-2022-32215"
    , "GET / HTTP/1.1\r\nHost: h\r\nX: a\r\n b\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I14 head: \\r\\nGET / HTTP/1.1\\r\\nHost: ", "RFC 9112 2.2"
    , "\r\nGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("GET","/","")] [200]) )
  , ( "I15 head: \\nGET / HTTP/1.1\\r\\nHost: h", "RFC 9112 2.2"
    , "\nGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "I16 head: POST / HTTP/1.1\\r\\nHost: h", "RFC 9112 2.2"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\n\r\nhello\r\nGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("POST","/","hello"),("GET","/","")] [200,200]) )
  , ( "I17 head: GET / HTTP/1.1\\r\\nHost: h\\r", "RFC 9112 5.2"
    , "GET / HTTP/1.1\r\nHost: h\r\n \r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J01 request line: GET  / HTTP/1.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET  / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J02 request line: GET\\t/\\tHTTP/1.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET\t/\tHTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J03 request line: GET\\x0b/ HTTP/1.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET\x0b/ HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J04 request line: GET\\x0c/ HTTP/1.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET\x0c/ HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J05 request line: GET\\r/ HTTP/1.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET\r/ HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J06 request line: GET / HTTP/1.1 \\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET / HTTP/1.1 \r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J07 request line:  GET / HTTP/1.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , " GET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J08 request line: GET /admin HTTP/1.1 /fakepat", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET /admin HTTP/1.1 /fakepath HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J09 request line: GET / http/1.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET / http/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J10 request line: GET / HTTP/1.10\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET / HTTP/1.10\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J11 request line: GET / HTTP/01.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET / HTTP/01.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J12 request line: GET / HTTP/1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET / HTTP/1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J13 request line: GET / HTTP/1.2\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET / HTTP/1.2\r\nHost: h\r\n\r\n"
    , (Outcome [("GET","/","")] [200]) )
  , ( "J14 request line: GET / HTTP/2.0\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET / HTTP/2.0\r\nHost: h\r\n\r\n"
    , (Outcome [] [505]) )
  , ( "J15 request line: GET /\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET /\r\n"
    , (Outcome [] [400]) )
  , ( "J16 request line: GET / HTTP/1.0\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET / HTTP/1.0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J17 request line: POST / HTTP/1.0\\r\\nConnection:", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "POST / HTTP/1.0\r\nConnection: keep-alive\r\nContent-Length: 5\r\n\r\nhelloGET / HTTP/1.0\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J18 request line: POST / HTTP/1.0\\r\\n\\r\\nhello", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "POST / HTTP/1.0\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "J19 request line: GET http://h/ HTTP/1.1\\r\\nHost", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET http://h/ HTTP/1.1\r\nHost: other\r\n\r\n"
    , (Outcome [("GET","/","")] [200]) )
  , ( "J20 request line: GET http://h/ HTTP/1.1\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET http://h/ HTTP/1.1\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J21 request line: GET https://psres.net/assets", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET https://psres.net/assets HTTP/1.1\r\nX: y\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J22 request line: GET * HTTP/1.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET * HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J23 request line: OPTIONS * HTTP/1.1\\r\\nHost: h\\r", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "OPTIONS * HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("OPTIONS","TargetAsterisk","")] [200]) )
  , ( "J24 request line: GET /#x HTTP/1.1\\r\\nHost: h\\r\\n\\r", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "GET /#x HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "J25 request line: get / HTTP/1.1\\r\\nHost: h\\r\\n\\r\\n", "RFC 9112 3; PortSwigger, HTTP/2: The Sequel (2021)"
    , "get / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("get","/","")] [200]) )
  , ( "K01 Host: \\r\\n", "RFC 9112 3.2; PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET / HTTP/1.1\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "K02 Host: Host: h\\r\\nHost: evil\\r\\n\\r\\n", "RFC 9112 3.2; PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET / HTTP/1.1\r\nHost: h\r\nHost: evil\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "K03 Host: Host: h, evil\\r\\n\\r\\n", "RFC 9112 3.2; PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET / HTTP/1.1\r\nHost: h, evil\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "K04 Host: Host: h\\r\\n Host: x/x\\r\\n\\r\\n", "RFC 9112 3.2; PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET / HTTP/1.1\r\nHost: h\r\n Host: x/x\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "K05 Host: Host : foo/bar\\r\\n\\r\\n", "RFC 9112 3.2; PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET / HTTP/1.1\r\nHost : foo/bar\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "K06 Host: Host: foo/bar\\r\\n\\r\\n", "RFC 9112 3.2; PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET / HTTP/1.1\r\nHost: foo/bar\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "K07 Host: Host: psres.net: 443\\r\\n\\r\\n", "RFC 9112 3.2; PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET / HTTP/1.1\r\nHost: psres.net: 443\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "L01 CL.0/0.CL: POST / HTTP/1.1\\r\\nHost: h\\r\\n", "PortSwigger, Browser-Powered Desync (2022); PortSwigger, HTTP/1.1 Must Die (2025)"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 3\r\n\r\nxyzGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("POST","/","xyz"),("GET","/","")] [200,200]) )
  , ( "L02 CL.0/0.CL: POST /robots.txt HTTP/1.1\\r", "PortSwigger, Browser-Powered Desync (2022); PortSwigger, HTTP/1.1 Must Die (2025)"
    , "POST /robots.txt HTTP/1.1\r\nHost: h\r\nContent-Length: 3\r\n\r\nxyzGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("POST","/robots.txt","xyz"),("GET","/","")] [200,200]) )
  , ( "L03 CL.0/0.CL: GET /style.css HTTP/1.1\\r\\nH", "PortSwigger, Browser-Powered Desync (2022); PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET /style.css HTTP/1.1\r\nHost: h\r\nFoo: bar\r\n Content-Length: 23\r\n\r\nGET /404 HTTP/1.1\r\nX: y"
    , (Outcome [] [400]) )
  , ( "L04 CL.0/0.CL: GET /con HTTP/1.1\\r\\nHost: h", "PortSwigger, Browser-Powered Desync (2022); PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET /con HTTP/1.1\r\nHost: h\r\nContent-Length: 7\r\n\r\nGET / H"
    , (Outcome [("GET","/con","GET / H")] [200]) )
  , ( "L05 CL.0/0.CL: GET /Logon HTTP/1.1\\r\\nHost:", "PortSwigger, Browser-Powered Desync (2022); PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET /Logon HTTP/1.1\r\nHost: h\r\nContent-Length:\r\n 7\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "L06 CL.0/0.CL: POST /nul HTTP/1.1\\r\\nConten", "PortSwigger, Browser-Powered Desync (2022); PortSwigger, HTTP/1.1 Must Die (2025)"
    , "POST /nul HTTP/1.1\r\nContent-length:\r\n 163\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "L07 CL.0/0.CL: OPTIONS / HTTP/1.1\\r\\nHost: ", "PortSwigger, Browser-Powered Desync (2022); PortSwigger, HTTP/1.1 Must Die (2025)"
    , "OPTIONS / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\n\r\nGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("OPTIONS","/","hello"),("GET","/","")] [200,200]) )
  , ( "L08 CL.0/0.CL: GET / HTTP/1.1\\r\\nHost: h\\r\\nC", "PortSwigger, Browser-Powered Desync (2022); PortSwigger, HTTP/1.1 Must Die (2025)"
    , "GET / HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\n\r\nhelloGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("GET","/","hello"),("GET","/","")] [200,200]) )
  , ( "M01 Expect: POST / HTTP/1.1\\r\\nHost: h\\r\\nExpe", "PortSwigger, HTTP/1.1 Must Die (2025); RFC 9110 10.1.1"
    , "POST / HTTP/1.1\r\nHost: h\r\nExpect: 100-continue\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [("POST","/","hello")] [100,200]) )
  , ( "M02 Expect: GET /logout HTTP/1.1\\r\\nHost: h\\r", "PortSwigger, HTTP/1.1 Must Die (2025); RFC 9110 10.1.1"
    , "GET /logout HTTP/1.1\r\nHost: h\r\nExpect: 100-continue\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [("GET","/logout","hello")] [100,200]) )
  , ( "M03 Expect: HEAD / HTTP/1.1\\r\\nHost: h\\r\\nCont", "PortSwigger, HTTP/1.1 Must Die (2025); RFC 9110 10.1.1"
    , "HEAD / HTTP/1.1\r\nHost: h\r\nContent-Length: 6\r\nExpect: 100-continue\r\n\r\nxxxxxx"
    , (Outcome [("HEAD","/","xxxxxx")] [100,200]) )
  , ( "M04 Expect: POST / HTTP/1.1\\r\\nHost: h\\r\\nCont", "PortSwigger, HTTP/1.1 Must Die (2025); RFC 9110 10.1.1"
    , "POST / HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\nExpect: y 100-continue\r\n\r\nhello"
    , (Outcome [] [417]) )
  , ( "M05 Expect: OPTIONS /anything HTTP/1.1\\r\\nHo", "PortSwigger, HTTP/1.1 Must Die (2025); RFC 9110 10.1.1"
    , "OPTIONS /anything HTTP/1.1\r\nHost: h\r\nExpect:\r\n 100-continue\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "M06 Expect: POST / HTTP/1.0\\r\\nExpect: 100-c", "PortSwigger, HTTP/1.1 Must Die (2025); RFC 9110 10.1.1"
    , "POST / HTTP/1.0\r\nExpect: 100-continue\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [] [400]) )
  , ( "M07 Expect: POST / HTTP/1.1\\r\\nHost: h\\r\\nExpe", "PortSwigger, HTTP/1.1 Must Die (2025); RFC 9110 10.1.1"
    , "POST / HTTP/1.1\r\nHost: h\r\nExpect: 100-Continue\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [("POST","/","hello")] [100,200]) )
  , ( "M08 Expect: POST / HTTP/1.1\\r\\nHost: h\\r\\nExpe", "PortSwigger, HTTP/1.1 Must Die (2025); RFC 9110 10.1.1"
    , "POST / HTTP/1.1\r\nHost: h\r\nExpect: 100-continue, foo\r\nContent-Length: 5\r\n\r\nhello"
    , (Outcome [] [417]) )
  , ( "M09 Expect: GET / HTTP/1.1\\r\\nHost: h\\r\\nExpec", "PortSwigger, HTTP/1.1 Must Die (2025); RFC 9110 10.1.1"
    , "GET / HTTP/1.1\r\nHost: h\r\nExpect: 100-continue\r\n\r\n"
    , (Outcome [("GET","/","")] [200]) )
  , ( "N01 pipelining: GET /a HTTP/1.1\\r\\nHost: h\\r\\n", "RFC 9112 9.3"
    , "GET /a HTTP/1.1\r\nHost: h\r\n\r\nGET /b HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("GET","/a",""),("GET","/b","")] [200,200]) )
  , ( "N02 pipelining: GET /a HTTP/1.1\\r\\nHost: h\\r\\n", "RFC 9112 9.3"
    , "GET /a HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\nGET /b HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("GET","/a","")] [200]) )
  , ( "N03 pipelining: GET  / HTTP/1.1\\r\\nHost: h\\r\\n", "RFC 9112 9.3"
    , "GET  / HTTP/1.1\r\nHost: h\r\n\r\nGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [] [400]) )
  , ( "N04 pipelining: POST / HTTP/1.1\\r\\nHost: h\\r\\n", "RFC 9112 9.3"
    , "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\nGET / HTTP/1.1\r\nHost: h\r\n\r\n"
    , (Outcome [("POST","/",""),("GET","/","")] [200,200]) )
  ]
