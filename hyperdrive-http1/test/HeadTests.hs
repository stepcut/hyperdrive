{-# LANGUAGE OverloadedStrings, PatternSynonyms, QuasiQuotes #-}
module HeadTests (headTests, genInput, tight) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (sort)
import Data.Maybe (fromJust)
import Hyperdrive.ABNF.Generate (nearMisses, validStrings)
import Hyperdrive.ABNF.Grammar (mkGrammar)
import Hyperdrive.ABNF.HTTP (rfc3986, rfc9110, rfc9110Errata, rfc9112, rfc9112Errata, withErrata)
import Hyperdrive.ABNF.QQ (abnf)
import Hyperdrive.ABNF.Recognize (Library, ListForm(..), library, matches)
import Hyperdrive.ABNF.Types (mkRuleName)
import Hyperdrive.HTTP1.Head
import Hyperdrive.Semantics.Field
import Hyperdrive.Semantics.Message (HttpVersion(..))
import Hyperdrive.Semantics.Method (methodBytes)
import Hyperdrive.Semantics.Status (statusCode)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

headTests :: TestTree
headTests = testGroup "Request head (RFC 9112 Sections 2 to 5)"
  [ testProperty "agrees with RFC 9112's grammar, on generated heads and near misses" prop_grammar
  , testProperty "reading in pieces gives the same result as reading at once" (prop_incremental defaultLimits)
  , testProperty "the same with tight limits, where a limit and a bad octet compete" (prop_incremental tight)
  , testProperty "what is parsed is what was sent" prop_contents
  , testProperty "limits, at their boundaries" prop_limits
  , testProperty "the one-pass field lines agree with the line-by-line parse" prop_scanFieldLines
  , testProperty "every octet in a field name, the same in the one-pass field lines" prop_scanNameOctets
  , testProperty "well-known field names in any case, and names one octet from them" prop_scanKnownNames
  , testProperty "searching for CRLF and CRLF CRLF agrees with breakSubstring" prop_indexCRLF
  , testProperty "checking values eight octets at a time agrees with one at a time" prop_allValueOctets
  , testProperty "each rule, by example" prop_examples
  , testProperty "the status for each error" prop_statuses
  ]

------------------------------------------------------------------------------
-- the grammar
------------------------------------------------------------------------------

-- = https://www.rfc-editor.org/rfc/rfc9112#section-2.1
-- # HTTP-message   = start-line CRLF
-- # *( field-line CRLF )
-- # CRLF
-- # [ message-body ]

-- | The head of a request as RFC 9112 defines it, from its own rules,
-- except that the request target is any visible ASCII here: it is
-- checked when it becomes a target.
grammarLibrary :: Library
grammarLibrary = library
  [ ("T", grammar [abnf|
      head         = request-line CRLF *( field-line CRLF ) CRLF
      request-line = method SP target SP HTTP-version
      ; heads of HTTP/1.x requests, which most generated inputs should be
      head-1       = method SP target SP %s"HTTP/1." DIGIT CRLF *( field-line CRLF ) CRLF
      target       = 1*%x21-7E
      method       = <method, see [HTTP/1.1], Section 3.1>
      HTTP-version = <HTTP-version, see [HTTP/1.1], Section 2.3>
      field-line   = <field-line, see [HTTP/1.1], Section 5>
      |])
  , ("HTTP/1.1", grammar (withErrata rfc9112Errata rfc9112))
  , ("HTTP", grammar (withErrata rfc9110Errata rfc9110))
  , ("URI", grammar rfc3986) ]
  where grammar = either (error . show) id . mkGrammar

isHead :: ByteString -> Bool
isHead = either (error . show) id . matches Recipient grammarLibrary "T" (fromJust (mkRuleName "head"))

genHead, genHead1, nearHead :: Gen ByteString
genHead  = either (error . show) id (validStrings Recipient grammarLibrary "T" (fromJust (mkRuleName "head")))
genHead1 = either (error . show) id (validStrings Recipient grammarLibrary "T" (fromJust (mkRuleName "head-1")))
nearHead = either (error . show) id (nearMisses Recipient grammarLibrary "T" (fromJust (mkRuleName "head-1")))

-- | heads, near misses, with empty lines before and a body after
genInput :: Gen ByteString
genInput = do
  h <- resize 20 (frequency [(2, genHead1), (1, genHead), (2, nearHead)])
  before <- elements ["", "", "", "\r\n", "\r\n\r\n"]
  trailing <- elements ["", "", "body", "GET / HTTP/1.1\r\n\r\n"]
  pure (before <> h <> trailing)

-- | What the result should be: the head runs from after any empty lines
-- to the first empty line that ends it, and is complete exactly when it
-- matches the grammar with HTTP major version 1.
expected :: ByteString -> Either String Int
expected s =
  let start = skip 0
      skip i = if B.take 2 (B.drop i s) == "\r\n" then skip (i + 2) else i
  in case B.breakSubstring "\r\n\r\n" (B.drop start s) of
       -- unfinished: an error once something shows it cannot become a
       -- head: a bare LF or CR, or a finished line the grammar refuses
       (_, rest) | B.null rest -> if cannotBeHead (B.drop start s) then Left "error" else Left "incomplete"
       (before, _) ->
         let candidate = B.take (B.length before + 4) (B.drop start s)
             major = B.take 1 (B.drop 6 (snd (B.breakSubstring " HTTP/" (C.takeWhile (/= '\r') candidate))))
         in if not (isHead candidate) then Left "error"
            else if major == "1" then Right (start + B.length candidate)
            else Left "505"

-- | Whether an unfinished head already cannot become one: an LF without
-- a CR before it, a CR followed by anything but LF, or a line ended by
-- CRLF that is not a request line (the first) or a field line.
cannotBeHead :: ByteString -> Bool
cannotBeHead b = bare || any not (zipWith fits [0 :: Int ..] finished)
  where
    bare = or [ (B.index b i == 0x0A && (i == 0 || B.index b (i - 1) /= 0x0D))
                || (B.index b i == 0x0D && i + 1 < B.length b && B.index b (i + 1) /= 0x0A)
              | i <- [0 .. B.length b - 1] ]
    -- the lines ended by CRLF; the last piece is unfinished
    finished = init (splitOn b)
    splitOn x = case B.breakSubstring "\r\n" x of
      (l, r) | B.null r -> [l]
             | otherwise -> l : splitOn (B.drop 2 r)
    fits 0 l = rule "request-line" l
    fits _ l = rule "field-line" l
    rule r = either (error . show) id . matches Recipient grammarLibrary "T" (fromJust (mkRuleName r))

outcome :: HeadResult -> Either String Int
outcome r = case r of
  HeadIncomplete _                    -> Left "incomplete"
  HeadComplete _ n                    -> Right n
  HeadError (UnsupportedVersion _)    -> Left "505"
  HeadError _                         -> Left "error"

-- = https://www.rfc-editor.org/rfc/rfc9112#section-5
-- # field-line   = field-name ":" OWS field-value OWS

-- = https://www.rfc-editor.org/rfc/rfc9112#section-3
-- # request-line   = method SP request-target SP HTTP-version
prop_grammar :: Property
prop_grammar = checkCoverage $ withMaxSuccess 2000 $ forAll genInput $ \s ->
  let want = expected s
  in cover 20 (either (const False) (const True) want) "complete" $
     cover 15 (want == Left "error") "rejected" $
     cover 2 (want == Left "505") "unsupported version" $
     counterexample (show s) $
       outcome (parseRequestHead defaultLimits 0 s) === want

-- | The input arrives in pieces; after each, the parser is called again
-- with where its last search stopped. Until the head is complete the
-- result is incomplete (or an early rejection), and in the end it is
-- what parsing all of it at once gives.
-- | Limits small enough that generated heads reach them, so that which
-- error comes first (by the octet that shows it) is tested.
tight :: Limits
tight = defaultLimits { maxRequestLine = 12, maxFieldSection = 24, maxFields = 2 }

prop_incremental :: Limits -> Property
prop_incremental limits = withMaxSuccess 1000 $ forAll genInput $ \s ->
  forAll (sort <$> listOf (choose (0, B.length s))) $ \cuts ->
    let once' = parseRequestHead limits 0 s
        go _ [] = Nothing
        go searched (n : ns) = case parseRequestHead limits searched (B.take n s) of
          HeadIncomplete k -> go k ns
          r                -> Just (n, r)
        final = case go 0 (cuts ++ [B.length s]) of
          Just (_, r) -> r
          Nothing     -> parseRequestHead limits 0 s
    in counterexample (show (s, cuts)) $ show final === show once'

-- | A head built from known parts parses back to those parts.
prop_contents :: Property
prop_contents = withMaxSuccess 500 $
  forAll (elements ["GET", "POST", "PATCH", "X-Custom!"]) $ \m ->
  forAll (elements ["/", "/a/b?c=d", "*", "example.com:443", "http://example.com/x"]) $ \t ->
  forAll (elements [0, 1 :: Int]) $ \minor ->
  forAll (listOf ((,) <$> elements ["Host", "accept", "X-A", "Cookie"] <*> elements ["v", "a b", "", "\xFFx", "1, 2"])) $ \fs ->
    let wire = m <> " " <> t <> " HTTP/1." <> C.pack (show minor) <> "\r\n"
               <> B.concat [ n <> ":" <> sp <> v <> "\r\n" | ((n, v), sp) <- zip fs (cycle [" ", "", "\t "]) ] <> "\r\n"
    in case parseRequestHead defaultLimits 0 (wire <> "rest") of
         HeadComplete h n ->
           counterexample (show wire) $
             (methodBytes (headMethod h), headTarget h, headVersion h, n)
               === (m, t, HttpVersion 1 (fromIntegral minor), B.length wire)
             .&&. [ (fieldNameBytes k, fieldValueBytes v) | (k, v) <- fieldsToList (headFields h) ]
                    === [ (C.map toLower' k, v) | (k, v) <- fs ]
         r -> counterexample (show (wire, r)) False
  where toLower' c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

-- | The fast path's 'scanFieldLines' accepts exactly the sections that
-- splitting into lines, 'checkLine' and 'parseFieldLine' accept, within
-- the limit on lines, and gives the same fields.
prop_scanFieldLines :: Property
prop_scanFieldLines = checkCoverage $ withMaxSuccess 5000 $
  forAll (elements [0, 1, 2, 3, 100]) $ \limit ->
  forAll genSection $ \s ->
    let ls = splitOn s
        reference = do
          mapM_ checkLine ls
          if length ls > limit then Left TooManyFields else Right ()
          fieldsFromList <$> mapM parseFieldLine ls
    in counterexample (show (s, ls)) $
         cover 30 (either (const False) (const True) reference) "valid" $
         scanFieldLines limit s === either (const Nothing) Just reference
  where
    -- lines of names, colons, whitespace and value octets, and now and
    -- then an octet that does not belong
    genSection = B.intercalate "\r\n" <$> resize 6 (listOf1 genLine)
    genLine = frequency
      [ (30, (\n ws1 v ws2 -> n <> ":" <> ws1 <> v <> ws2) <$> oneof [part1 nameOctets, commonName] <*> part ows <*> part valueOctets <*> part ows)
      , (1, B.pack <$> listOf (elements (B.unpack (nameOctets <> ows <> valueOctets <> odd'))))
      ]
    part cs = B.pack <$> resize 4 (listOf (elements (B.unpack cs)))
    -- common names and near misses, in any mixture of cases
    commonName = do
      n <- elements ["host", "user-agent", "accept-encoding", "sec-fetch-mode", "te", "x-requested-with", "hosts", "user_agent", "accept-encodinf", "~ost", "^ost"]
      B.pack <$> mapM (\w -> elements [w, upper w]) (B.unpack n)
    upper w = if w >= 0x61 && w <= 0x7A then w - 0x20 else w
    part1 cs = B.pack <$> resize 4 (listOf1 (elements (B.unpack cs)))
    nameOctets = "aZ-!~^09"
    ows = " \t"
    valueOctets = "aZ\"(,;=\x80\xFF"
    odd' = ":\r\n\x00\x7F\x1F \t"
    splitOn bs = case B.breakSubstring "\r\n" bs of
      (l, rest) | B.null rest -> [l]
                | otherwise   -> l : splitOn (B.drop 2 rest)

-- | Each of the 256 octets at the start, in the middle and at the end
-- of a field name: 'scanFieldLines' accepts and lower-cases what
-- 'checkLine' and 'parseFieldLine' do.
prop_scanNameOctets :: Property
prop_scanNameOctets = once $ conjoin
  [ counterexample (show l) $
      scanFieldLines 1 l === either (const Nothing) (Just . fieldsFromList . (: [])) (checkLine l >> parseFieldLine l)
  | w <- [minBound .. maxBound]
  , l <- [B.cons w "b: v", "A" <> B.cons w "b: v", "Ab" <> B.cons w ": v", B.cons w ": v"]
         -- and at each place in a name read eight octets at a time
         ++ [ B.take i name <> B.cons w (B.drop (i + 1) name) <> rest
            | name <- ["accept-language-x", "Accept-Language-X"], i <- [0 .. B.length name - 1], rest <- [": v", ":", ""] ]
  ]

-- | Names a request usually has (which 'scanFieldLines' does not copy
-- to lower-case) and some it does not: all in upper case, with one
-- upper-case letter at each place, and with each octet in turn changed
-- to another octet, one shorter and one longer. The fields are those
-- of 'parseFieldLine'.
prop_scanKnownNames :: Property
prop_scanKnownNames = once $ conjoin
  [ counterexample (show l) $
      scanFieldLines 1 l === either (const Nothing) (Just . fieldsFromList . (: [])) (checkLine l >> parseFieldLine l)
  | name <- names
  , variant <- [name, B.map upper name, B.init name, name <> "e", name <> "E"]
      ++ [ B.take i name <> B.cons w (B.drop (i + 1) name)
         | i <- [0 .. B.length name - 1]
         , let c = B.index name i
         , w <- [upper c, c + 1, upper c + 1, c - 1, c + 0x20, c - 0x20, 0x5E, 0x5F, 0x7E, 0x2D, 0x30] ]
  , let l = variant <> ": v"
  ]
  where
    upper w = if w >= 0x61 && w <= 0x7A then w - 0x20 else w
    names =
      [ "accept", "accept-charset", "accept-encoding", "accept-language", "authorization"
      , "cache-control", "connection", "content-encoding", "content-length", "content-type"
      , "cookie", "date", "dnt", "expect", "forwarded", "host", "if-match"
      , "if-modified-since", "if-none-match", "if-range", "if-unmodified-since", "keep-alive"
      , "origin", "pragma", "priority", "proxy-authorization", "range", "referer"
      , "sec-ch-ua", "sec-ch-ua-mobile", "sec-ch-ua-platform", "sec-fetch-dest"
      , "sec-fetch-mode", "sec-fetch-site", "sec-fetch-user", "sec-gpc", "te", "trailer"
      , "transfer-encoding", "upgrade", "upgrade-insecure-requests", "user-agent", "via"
      , "x-forwarded-for", "x-forwarded-host", "x-forwarded-proto", "x-real-ip"
      , "x-requested-with", "x-unknown-name", "q", "x_y~z^0"
      ]

-- | Values of any length, mostly valid, with an octet that may not be
-- (or HTAB, which may) at any position: the eight-at-a-time check
-- agrees with checking each octet.
prop_allValueOctets :: Property
prop_allValueOctets = checkCoverage $ withMaxSuccess 5000 $
  forAll (choose (0, 40)) $ \n ->
  forAll (B.pack <$> vectorOf n (elements [0x61, 0x20, 0x7E, 0x80, 0xFF, 0x21])) $ \base ->
  forAll (choose (0, max 0 (n - 1))) $ \i ->
  forAll (elements [0x09, 0x00, 0x0A, 0x0D, 0x1F, 0x7F, 0x20, 0x7E, 0x80, 0x8F]) $ \w ->
    let s = if n == 0 then base else B.take i base <> B.singleton w <> B.drop (i + 1) base
        expected = B.all (\o -> (o >= 0x20 && o /= 0x7F) || o == 0x09) s
    in cover 30 expected "valid" $ cover 30 (not expected) "invalid" $ cover 20 (n >= 16) "two words or more" $
         allValueOctets s === expected

-- | The searches by memchr find what breakSubstring finds, on strings
-- dense in CR and LF.
prop_indexCRLF :: Property
prop_indexCRLF = withMaxSuccess 5000 $
  forAll (B.pack <$> listOf (elements [0x0D, 0x0A, 0x0D, 0x0A, 0x61, 0x20])) $ \s ->
    (indexCRLFCRLF s, indexCRLF s) === (index "\r\n\r\n" s, index "\r\n" s)
  where
    index p s = case B.breakSubstring p s of
      (before, after) | B.null after -> Nothing
                      | otherwise    -> Just (B.length before)

------------------------------------------------------------------------------
-- limits
------------------------------------------------------------------------------

-- = https://www.rfc-editor.org/rfc/rfc9112#section-3
-- # It is RECOMMENDED that all HTTP senders and recipients
-- # support, at a minimum, request-line lengths of 8000 octets.
prop_limits :: Property
prop_limits = once $ conjoin
  [ -- a request line of exactly the limit, and one octet more
    property (ok (requestLine 8192 <> "\r\n\r\n"))
  , err (requestLine 8193 <> "\r\n\r\n") === Just RequestTargetTooLong
    -- rejected before the head is complete, but not at exactly the limit
  , err (requestLine 9000) === Just RequestTargetTooLong
  , err (requestLine 8193) === Just RequestTargetTooLong
  , err (requestLine 8192) === Nothing
  , err (requestLine 8192 <> "\r\nHost: a\r\n") === Nothing
  , err (C.replicate 9000 'G') === Just MethodTooLong
  , ok (requestLine 8000)  === False
    -- the field section: 32 KiB with its CRLFs and the final empty line
    -- one field line, its CRLF and the final CRLF: 32 KiB, then one more
  , property (ok (head' [fieldOf (32768 - 4)]))
  , err (head' [fieldOf (32768 - 3)]) === Just FieldSectionTooLarge
  , err ("GET / HTTP/1.1\r\n" <> C.replicate 40000 'a') === Just FieldSectionTooLarge
    -- the number of field lines
  , property (ok (head' (replicate 100 "a: b")))
  , err (head' (replicate 101 "a: b")) === Just TooManyFields
    -- exactly the limit, with one line malformed: that is the error
  , err (head' (replicate 99 "a: b" ++ ["a b"])) === Just InvalidFieldLine
  ]
  where
    -- a request line of n octets
    requestLine n = "GET /" <> C.replicate (n - 14) 'a' <> " HTTP/1.1"
    head' fs = "GET / HTTP/1.1\r\n" <> B.concat [ f <> "\r\n" | f <- fs ] <> "\r\n"
    -- a field line of n octets
    fieldOf n = "a: " <> C.replicate (n - 3) 'b'
    ok s = case parseRequestHead defaultLimits 0 s of
      HeadComplete _ _ -> True
      _                -> False
    err s = case parseRequestHead defaultLimits 0 s of
      HeadError e -> Just e
      _           -> Nothing

------------------------------------------------------------------------------
-- examples
------------------------------------------------------------------------------

-- = https://www.rfc-editor.org/rfc/rfc9112#section-2.2
-- # Although the line terminator for the start-line and fields is the
-- # sequence CRLF, a recipient MAY recognize a single LF as a line
-- # terminator and ignore any preceding CR.

-- = https://www.rfc-editor.org/rfc/rfc9112#section-2.2
-- # A recipient of such a bare CR MUST consider that element to be
-- # invalid or replace each bare CR with SP before processing the element
-- # or forwarding the message.

-- = https://www.rfc-editor.org/rfc/rfc9112#section-2.2
-- # A recipient that receives whitespace between the start-line and the
-- # first header field MUST either reject the message as invalid or
-- # consume each whitespace-preceded line without further processing of
-- # it

-- = https://www.rfc-editor.org/rfc/rfc9112#section-5.1
-- # A
-- # server MUST reject, with a response status code of 400 (Bad Request),
-- # any received request message that contains whitespace between a
-- # header field name and colon.

-- = https://www.rfc-editor.org/rfc/rfc9112#section-5.2
-- # A server that receives an obs-fold in a request message that is not
-- # within a "message/http" container MUST either reject the message by
-- # sending a 400 (Bad Request), preferably with a representation
-- # explaining that obsolete line folding is unacceptable, or replace
-- # each received obs-fold with one or more SP octets prior to
-- # interpreting the field value or forwarding the message downstream.

-- = https://www.rfc-editor.org/rfc/rfc9112#section-3
-- # Although the request-line grammar rule requires that each of the
-- # component elements be separated by a single SP octet, recipients MAY
-- # instead parse on whitespace-delimited word boundaries
prop_examples :: Property
prop_examples = once $ conjoin
  [ result "GET / HTTP/1.1\r\nHost: a\r\n\r\n" === "complete 27"
  , result "\r\n\r\nGET / HTTP/1.1\r\n\r\n" === "complete 22"
  , result "GET / HTTP/1.1\r\nHost: a\r\n" === "incomplete"
  -- bare LFs: refused at once, not left waiting for a CRLF CRLF that
  -- will not come
  , result "GET / HTTP/1.1\nHost: a\n\n" === "BareLineFeed"
  , result "GET / HTTP/1.0\n\n" === "BareLineFeed"
  , result "GET / HTTP/1.1\r\nHost: a\n" === "BareLineFeed"
  , result "GET / HTTP/1.1\r\nHost: a\r" === "incomplete"
  , result "GET / HTTP/1.1\r\nHost: a\n\r\n\r\n" === "BareLineFeed"
  , result "GET / HTTP/1.1\r\nHost: a\rb\r\n\r\n" === "BareCarriageReturn"
  , result "GET / HTTP/1.1\r\n Host: a\r\n\r\n" === "LineFolding"
  , result "GET / HTTP/1.1\r\nHost: a\r\n b\r\n\r\n" === "LineFolding"
  , result "GET / HTTP/1.1\r\n\tHost: a\r\n\r\n" === "LineFolding"
  , result "GET / HTTP/1.x\r\n\r\n" === "InvalidRequestLine"
  , result "GET / HTTP/1.1\r\nHost : a\r\n\r\n" === "WhitespaceBeforeColon"
  , result "GET / HTTP/1.1\r\nHost\t: a\r\n\r\n" === "WhitespaceBeforeColon"
  , result "GET / HTTP/1.1\r\nHost a\r\n\r\n" === "InvalidFieldLine"
  , result "GET / HTTP/1.1\r\n: a\r\n\r\n" === "InvalidFieldLine"
  , result "GET / HTTP/1.1\r\nHost: a\0b\r\n\r\n" === "InvalidFieldValue ContainsCRLFNUL"
  , result "GET / HTTP/1.1\r\nHost: a\DELb\r\n\r\n" === "InvalidFieldValue ContainsCTL"
  , result "GET / HTTP/1.1\r\nHost: a\x1F\&b\r\n\r\n" === "InvalidFieldValue ContainsCTL"
  , result "GET / HTTP/1.1\r\nHost: a\tb \x80\xFF\r\n\r\n" === "complete 32"
  , result "GET  / HTTP/1.1\r\n\r\n" === "InvalidRequestLine"
  , result "GET\t/ HTTP/1.1\r\n\r\n" === "InvalidRequestLine"
  , result "GET / HTTP/1.1 \r\n\r\n" === "InvalidRequestLine"
  , result "GET / http/1.1\r\n\r\n" === "InvalidRequestLine"
  , result "GET / HTTP/1.10\r\n\r\n" === "InvalidRequestLine"
  , result "GET / HTTP/1\r\n\r\n" === "InvalidRequestLine"
  , result "GET /a\x80 HTTP/1.1\r\n\r\n" === "InvalidRequestLine"
  , result "G@T / HTTP/1.1\r\n\r\n" === "InvalidRequestLine"
  , result "GET / HTTP/2.0\r\n\r\n" === "UnsupportedVersion 2"
  , result "GET / HTTP/0.9\r\n\r\n" === "UnsupportedVersion 0"
  , result "GET / HTTP/1.0\r\n\r\n" === "complete 18"
  , result "GET / HTTP/1.9\r\n\r\n" === "complete 18"
  ]
  where
    result s = case parseRequestHead defaultLimits 0 s of
      HeadComplete _ n -> "complete " ++ show n
      HeadIncomplete _ -> "incomplete"
      HeadError e      -> show e

prop_statuses :: Property
prop_statuses = once $
  map (statusCode . headErrorStatus)
    [ MethodTooLong, RequestTargetTooLong, UnsupportedVersion 2, FieldSectionTooLarge, TooManyFields
    , RequestLineTooLong, InvalidRequestLine, BareLineFeed, BareCarriageReturn, LineFolding
    , WhitespaceBeforeColon, InvalidFieldLine ]
    === [501, 414, 505, 431, 431, 400, 400, 400, 400, 400, 400, 400]
