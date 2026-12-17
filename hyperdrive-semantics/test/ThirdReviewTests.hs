{-# LANGUAGE OverloadedStrings #-}
-- | Independent review tests for hyperdrive-semantics: ControlData,
-- StructuredField, Priority, Target and host-name syntax, written from
-- the RFCs and the documented API only. Each description cites the RFC
-- and section and quotes the text that justifies the expectation;
-- "POLICY" marks an expectation the RFC permits but does not require.
module ThirdReviewTests (thirdReviewTests) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.ByteString (ByteString)
import Data.Either (isLeft, isRight)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ratio ((%))
import Data.Word (Word16)

import Hyperdrive.Semantics.ControlData
import Hyperdrive.Semantics.Field
import Hyperdrive.Semantics.Method
import Hyperdrive.Semantics.Priority
import Hyperdrive.Semantics.Status
import Hyperdrive.Semantics.StructuredField
import Hyperdrive.Semantics.Target
import Hyperdrive.Semantics.URI

thirdReviewTests :: [(String, Bool)]
thirdReviewTests = concat
  [ controlTests
  , authorityTests
  , fieldValidityTests
  , connectionFieldTests
  , contentLengthTests
  , connectTests
  , underscoreTests
  , cookieTests
  , hostNamesContextTests
  , trailerTests
  , responseTests
  , sfTopLevelTests
  , sfListTests
  , sfDictionaryTests
  , sfParameterTests
  , sfNumberTests
  , sfStringTests
  , sfTokenTests
  , sfByteSequenceTests
  , sfBooleanDateTests
  , sfDisplayStringTests
  , sfLimitTests
  , sfSerializeTests
  , priorityTests
  , targetTests
  , hostNameTests
  ]

------------------------------------------------------------------------
-- Helpers

fn :: ByteString -> FieldName
fn n = fromMaybe (error ("bad field name " ++ show n)) (mkFieldName n)

fv :: ByteString -> FieldValue
fv v = either (\e -> error (show e)) id (mkFieldValue v)

mkFields :: [(ByteString, ByteString)] -> Fields
mkFields = fieldsFromList . map (\(n, v) -> (fn n, fv v))

rawFields :: Fields -> [(ByteString, ByteString)]
rawFields = map (\(n, v) -> (fieldNameBytes n, fieldValueBytes v)) . fieldsToList

auth :: ByteString -> Authority
auth a = either (\e -> error (show a ++ ": " ++ show e)) id (parseAuthority a)

hostOf :: ByteString -> Host
hostOf = authorityHost . auth

regName :: ByteString -> RegName
regName a = case hostOf a of
  HostRegName r -> r
  h -> error ("not a registered name: " ++ show h)

mkPath' :: ByteString -> Path
mkPath' p = fromMaybe (error ("bad path " ++ show p)) (mkPath p)

mkQuery' :: ByteString -> Query
mkQuery' q = fromMaybe (error ("bad query " ++ show q)) (mkQuery q)

ctx :: TargetContext
ctx = TargetContext
  { contextScheme = HTTPS
  , contextDefaultAuthority = Nothing
  , contextTrustedGateway = False
  , contextHostNames = AnyRegName
  }

ctxHttp :: TargetContext
ctxHttp = ctx { contextScheme = HTTP }

req :: [(ByteString, ByteString)] -> Either ControlDataError RequestControl
req = requestFromFields AllowUnderscores ctx

reqWith :: TargetContext -> [(ByteString, ByteString)] -> Either ControlDataError RequestControl
reqWith = requestFromFields AllowUnderscores

base :: [(ByteString, ByteString)]
base = [(":method", "GET"), (":scheme", "https"), (":authority", "example.com"), (":path", "/")]

set :: ByteString -> ByteString -> [(ByteString, ByteString)] -> [(ByteString, ByteString)]
set k v = map (\(n, x) -> if n == k then (n, v) else (n, x))

without :: ByteString -> [(ByteString, ByteString)] -> [(ByteString, ByteString)]
without k = filter ((/= k) . fst)

isMalformed :: Either ControlDataError a -> Bool
isMalformed (Left (Malformed _)) = True
isMalformed _ = False

malformedWith :: Malformation -> Either ControlDataError a -> Bool
malformedWith m (Left (Malformed m')) = m == m'
malformedWith _ _ = False

isRefused :: Either ControlDataError a -> Bool
isRefused (Left (Refused _ _)) = True
isRefused _ = False

refusedWith :: Refusal -> Either ControlDataError a -> Bool
refusedWith r (Left (Refused _ r')) = r == r'
refusedWith _ _ = False

refused :: Int -> Refusal -> Either ControlDataError a -> Bool
refused n r (Left (Refused s r')) = statusCode s == n && r == r'
refused _ _ _ = False

targetIs :: Target -> Either ControlDataError RequestControl -> Bool
targetIs t (Right rc) = controlTarget rc == t
targetIs _ _ = False

methodIs :: Method -> Either ControlDataError RequestControl -> Bool
methodIs m (Right rc) = controlMethod rc == m
methodIs _ _ = False

fieldsAre :: [(ByteString, ByteString)] -> Either ControlDataError RequestControl -> Bool
fieldsAre fs (Right rc) = rawFields (controlFields rc) == fs
fieldsAre _ _ = False

lengthIs :: Maybe Integer -> Either ControlDataError RequestControl -> Bool
lengthIs n (Right rc) = fmap fromIntegral (controlContentLength rc) == n
lengthIs _ _ = False

trailersAre :: Bool -> Either ControlDataError RequestControl -> Bool
trailersAre b (Right rc) = controlAcceptsTrailers rc == b
trailersAre _ _ = False

authorityIs :: Authority -> Either ControlDataError RequestControl -> Bool
authorityIs a (Right rc) = case controlTarget rc of
  TargetURI _ a' _ _ -> a == a'
  _ -> False
authorityIs _ _ = False

uri :: ByteString -> ByteString -> Maybe ByteString -> Target
uri a p q = TargetURI HTTPS (auth a) (mkPath' p) (mkQuery' <$> q)

-- Structured field helpers
item :: BareItem -> Member
item b = MemberItem (Item b [])

itemP :: BareItem -> Parameters -> Member
itemP b p = MemberItem (Item b p)

bareOf :: ByteString -> Maybe BareItem
bareOf s = (\(Item b _) -> b) <$> parseItem s

paramsOf :: ByteString -> Maybe Parameters
paramsOf s = (\(Item _ p) -> p) <$> parseItem s

tok :: ByteString -> BareItem
tok = SFToken

int :: Integer -> BareItem
int = SFInteger

dec :: Rational -> BareItem
dec = SFDecimal

------------------------------------------------------------------------
-- 1. ControlData: pseudo-header fields and control data

controlTests :: [(String, Bool)]
controlTests =
  [ ( "RFC 9113 s8.3.1: a request with exactly one :method, :scheme, :authority and :path (\"All HTTP/2 requests MUST include exactly one valid value for the :method, :scheme, and :path\") is accepted"
    , isRight (req base) )
  , ( "RFC 9113 s8.3.1: \":method ... includes the HTTP method\" -- the method of the base request is GET"
    , methodIs GET (req base) )
  , ( "RFC 9113 s8.3.1 / RFC 9110 s7.1: the target is reconstructed from :scheme, :authority and :path: https://example.com/"
    , targetIs (uri "example.com" "/" Nothing) (req base) )
  , ( "RFC 9113 s8.3: \"Pseudo-header fields are not HTTP header fields\" -- the pseudo-header fields do not appear among the header fields"
    , fieldsAre [] (req base) )
  , ( "RFC 9110 s8.6: no Content-Length means no declared length"
    , lengthIs Nothing (req base) )
  , ( "RFC 9110 s6.5.1: without \"trailers\" in TE the client has not said it accepts trailers"
    , trailersAre False (req base) )
  -- missing mandatory pseudo-headers
  , ( "RFC 9113 s8.3.1: \"An HTTP request that omits mandatory pseudo-header fields is malformed\" -- no :method"
    , isMalformed (req (without ":method" base)) )
  , ( "RFC 9113 s8.3.1 (API: MissingPseudoHeader carries the name): no :method is MissingPseudoHeader \":method\""
    , malformedWith (MissingPseudoHeader ":method") (req (without ":method" base)) )
  , ( "RFC 9113 s8.3.1: \"omits mandatory pseudo-header fields is malformed\" -- no :scheme"
    , isMalformed (req (without ":scheme" base)) )
  , ( "RFC 9113 s8.3.1: no :scheme is MissingPseudoHeader \":scheme\""
    , malformedWith (MissingPseudoHeader ":scheme") (req (without ":scheme" base)) )
  , ( "RFC 9113 s8.3.1: \"omits mandatory pseudo-header fields is malformed\" -- no :path"
    , isMalformed (req (without ":path" base)) )
  , ( "RFC 9113 s8.3.1: no :path is MissingPseudoHeader \":path\""
    , malformedWith (MissingPseudoHeader ":path") (req (without ":path" base)) )
  , ( "RFC 9113 s8.3.1: a request with only regular fields and no pseudo-header fields at all is malformed"
    , isMalformed (req [("accept", "*/*")]) )
  , ( "RFC 9113 s8.3.1: an empty field list is malformed (no :method)"
    , isMalformed (req []) )
  -- repeated pseudo-headers
  , ( "RFC 9113 s8.3: \"The same pseudo-header field name MUST NOT appear more than once in a field block ... MUST be treated as malformed\" -- :method twice, same value"
    , isMalformed (req (base ++ [(":method", "GET")])) )
  , ( "RFC 9113 s8.3: repeated :method is RepeatedPseudoHeader \":method\""
    , malformedWith (RepeatedPseudoHeader ":method") (req ((":method", "GET") : base)) )
  , ( "RFC 9113 s8.3: \"repeated pseudo-header field name MUST be treated as malformed\" -- :path twice, different values"
    , isMalformed (req (base ++ [(":path", "/other")])) )
  , ( "RFC 9113 s8.3: \"repeated pseudo-header field name MUST be treated as malformed\" -- :authority twice"
    , isMalformed (req (base ++ [(":authority", "example.com")])) )
  , ( "RFC 9113 s8.3: \"repeated pseudo-header field name MUST be treated as malformed\" -- :scheme twice"
    , isMalformed (req (base ++ [(":scheme", "https")])) )
  -- ordering
  , ( "RFC 9113 s8.3: \"a pseudo-header field that appears in a field block after a regular field line MUST be treated as malformed\""
    , isMalformed (req ([(":method", "GET"), (":scheme", "https"), ("accept", "*/*"), (":authority", "example.com"), (":path", "/")])) )
  , ( "RFC 9113 s8.3: pseudo-header after a regular field is PseudoHeaderAfterField with its name"
    , malformedWith (PseudoHeaderAfterField ":path") (req (without ":path" base ++ [("accept", "*/*"), (":path", "/")])) )
  , ( "RFC 9113 s8.3: pseudo-header after a regular field is malformed even when it is a repeat of an earlier one"
    , isMalformed (req (base ++ [("accept", "*/*"), (":method", "GET")])) )
  -- unknown / wrong-context pseudo-headers
  , ( "RFC 9113 s8.3: \"Endpoints MUST treat a request or response that contains undefined or invalid pseudo-header fields as malformed\" -- :foo"
    , isMalformed (req ((":foo", "bar") : base)) )
  , ( "RFC 9113 s8.3: an undefined pseudo-header is UnknownPseudoHeader with its name"
    , malformedWith (UnknownPseudoHeader ":foo") (req ((":foo", "bar") : base)) )
  , ( "RFC 9113 s8.3: \"pseudo-header fields defined for responses MUST NOT appear in requests\" -- :status in a request is malformed"
    , isMalformed (req ((":status", "200") : base)) )
  , ( "RFC 9113 s8.3 / RFC 8441 s4: :protocol is only defined once SETTINGS_ENABLE_CONNECT_PROTOCOL is negotiated, which this API cannot express, so it is an undefined pseudo-header: malformed"
    , isMalformed (req ((":protocol", "websocket") : base)) )
  , ( "RFC 9113 s8.3: a name consisting of a single colon is an undefined pseudo-header: malformed"
    , isMalformed (req ((":", "x") : base)) )
  , ( "RFC 9113 s8.2.1: \"A field name MUST NOT contain ... 0x41-0x5a\" -- :METHOD is malformed"
    , isMalformed (req ((":METHOD", "GET") : without ":method" base)) )
  , ( "RFC 9113 s8.3: \"::method\" is undefined: malformed"
    , isMalformed (req ((" :method", "GET") : without ":method" base)) )
  -- :method values
  , ( "RFC 9110 s9.1: \"method = token\" -- an empty :method is invalid: malformed"
    , isMalformed (req (set ":method" "" base)) )
  , ( "RFC 9110 s9.1: \"method = token\" -- a :method containing SP is invalid: malformed"
    , isMalformed (req (set ":method" "G ET" base)) )
  , ( "RFC 9110 s9.1: \"method = token\" -- a :method with a delimiter \"(\" is invalid: malformed"
    , isMalformed (req (set ":method" "GET(" base)) )
  , ( "RFC 9110 s9.1: \"The method token is case-sensitive\" -- \"get\" is a valid token and is a different method from GET"
    , methodIs (fromMaybe (error "mkMethod") (mkMethod "get")) (req (set ":method" "get" base)) && not (methodIs GET (req (set ":method" "get" base))) )
  , ( "RFC 9113 s8.2.1: \"A field value MUST NOT start or end with an ASCII whitespace character\" -- \" GET\" as :method is malformed"
    , isMalformed (req (set ":method" " GET" base)) )
  , ( "RFC 9113 s8.2.1: \"MUST NOT start or end with an ASCII whitespace\" -- \"GET \" as :method is malformed"
    , isMalformed (req (set ":method" "GET " base)) )
  , ( "RFC 9110 s9.1: an extension method token such as PURGE is accepted"
    , methodIs (fromMaybe (error "mkMethod") (mkMethod "PURGE")) (req (set ":method" "PURGE" base)) )
  -- :scheme values
  , ( "RFC 3986 s3.1: \"schemes are case-insensitive, the canonical form is lowercase\" -- :scheme HTTPS is the https scheme"
    , targetIs (uri "example.com" "/" Nothing) (req (set ":scheme" "HTTPS" base)) )
  , ( "RFC 3986 s3.1: \"scheme = ALPHA *( ALPHA / DIGIT / + / - / . )\" -- an empty :scheme is invalid: malformed (RFC 9113 s8.3)"
    , isMalformed (req (set ":scheme" "" base)) )
  , ( "RFC 3986 s3.1: scheme must start with ALPHA -- :scheme \"1http\" is invalid: malformed"
    , isMalformed (req (set ":scheme" "1http" base)) )
  , ( "RFC 3986 s3.1: a :scheme with SP is invalid: malformed"
    , isMalformed (req (set ":scheme" "ht tp" base)) )
  , ( "RFC 9113 s8.2.1: a :scheme with trailing SP is malformed"
    , isMalformed (req (set ":scheme" "https " base)) )
  , ( "RFC 3986 s3.1: a :scheme with \"://\" is invalid: malformed"
    , isMalformed (req (set ":scheme" "https://" base)) )
  , ( "RFC 9110 s7.4: \"a request for an https resource MUST be rejected unless it has been received over a connection that has been secured\" -- :scheme https on an http connection is rejected"
    , isLeft (reqWith ctxHttp base) )
  , ( "RFC 9110 s15.5.20: 421 \"does not match the connection context over which the request was received\" -- POLICY: :scheme https on an http connection is Refused 421 MisdirectedScheme"
    , refused 421 (MisdirectedScheme HTTPS) (reqWith ctxHttp base) )
  , ( "RFC 9110 s7.4: \"Unless the connection is from a trusted gateway\" -- with contextTrustedGateway an https target on an http connection is accepted"
    , targetIs (uri "example.com" "/" Nothing) (reqWith ctxHttp { contextTrustedGateway = True } base) )
  , ( "RFC 9112 s3.3: the scheme of the target is the request's :scheme -- :scheme http on an http connection gives an http target"
    , targetIs (TargetURI HTTP (auth "example.com") (mkPath' "/") Nothing) (reqWith ctxHttp (set ":scheme" "http" base)) )
  , ( "RFC 9110 s7.4: an origin server decides whether to serve a target -- POLICY: a scheme it does not serve (ftp) is refused"
    , isRefused (req (set ":scheme" "ftp" base)) )
  -- :path values
  , ( "RFC 9113 s8.3.1: \":path ... MUST NOT be empty for http or https URIs\" -- an empty :path is malformed"
    , isMalformed (req (set ":path" "" base)) )
  , ( "RFC 9113 s8.3.1: an empty :path is InvalidPseudoHeader \":path\""
    , malformedWith (InvalidPseudoHeader ":path") (req (set ":path" "" base)) )
  , ( "RFC 9110 s4.1: \"absolute-path = 1*( / segment )\" -- a :path not starting with \"/\" is invalid: malformed"
    , isMalformed (req (set ":path" "foo" base)) )
  , ( "RFC 9113 s8.3.1: :path is absolute-path with optional ? query -- \"?a\" alone is invalid: malformed"
    , isMalformed (req (set ":path" "?a" base)) )
  , ( "RFC 9110 s7.1: \"The target URI excludes the reference's fragment component\"; \"#\" is not in pchar or query -- a :path with a fragment is invalid: malformed"
    , isMalformed (req (set ":path" "/a#b" base)) )
  , ( "RFC 3986 s3.3: \"pchar = unreserved / pct-encoded / sub-delims / : / @\" -- a :path with SP is invalid: malformed"
    , isMalformed (req (set ":path" "/a b" base)) )
  , ( "RFC 3986 s2.1: \"pct-encoded = % HEXDIG HEXDIG\" -- \"/%zz\" is invalid: malformed"
    , isMalformed (req (set ":path" "/%zz" base)) )
  , ( "RFC 3986 s2.1: a truncated percent-encoding \"/%4\" is invalid: malformed"
    , isMalformed (req (set ":path" "/%4" base)) )
  , ( "RFC 3986 s3.3: \"|\" is not in pchar -- \"/a|b\" is invalid by the grammar: malformed"
    , isMalformed (req (set ":path" "/a|b" base)) )
  , ( "RFC 3986 s3.3: a non-ASCII octet is not in pchar -- malformed"
    , isMalformed (req (set ":path" "/a\x80" base)) )
  , ( "RFC 9113 s8.2.1: a :path with leading SP is malformed"
    , isMalformed (req (set ":path" " /" base)) )
  , ( "RFC 9113 s8.2.1: a :path with trailing SP is malformed"
    , isMalformed (req (set ":path" "/ " base)) )
  , ( "RFC 3986 s3.3: \"[\" and \"]\" are gen-delims, not pchar -- \"/a[1]\" is invalid: malformed"
    , isMalformed (req (set ":path" "/a[1]" base)) )
  , ( "RFC 9113 s8.3.1: \":path ... includes the path and query parts\" -- /a?b=c gives path /a and query b=c"
    , targetIs (uri "example.com" "/a" (Just "b=c")) (req (set ":path" "/a?b=c" base)) )
  , ( "RFC 3986 s3.4: \"query = *( pchar / / / ? )\" -- an empty query after \"?\" is a present, empty query"
    , targetIs (uri "example.com" "/a" (Just "")) (req (set ":path" "/a?" base)) )
  , ( "RFC 3986 s3.4: \"The characters slash and question mark may represent data within the query\" -- /a?b?c has query b?c"
    , targetIs (uri "example.com" "/a" (Just "b?c")) (req (set ":path" "/a?b?c" base)) )
  , ( "RFC 3986 s3.4: a slash in the query is data -- /a?b/c has query b/c"
    , targetIs (uri "example.com" "/a" (Just "b/c")) (req (set ":path" "/a?b/c" base)) )
  , ( "RFC 9110 s4.2.3: \"any HTTP component MAY perform normalization\" -- POLICY: the API keeps percent-encodings as received, so /%41 stays /%41"
    , targetIs (uri "example.com" "/%41" Nothing) (req (set ":path" "/%41" base)) )
  , ( "RFC 3986 s3.3: an encoded slash is part of a segment -- POLICY: /a%2Fb is kept as received"
    , targetIs (uri "example.com" "/a%2Fb" Nothing) (req (set ":path" "/a%2Fb" base)) )
  , ( "RFC 3986 s3.3: dot-segments are legal path segments -- POLICY: /a/../b is kept as received"
    , targetIs (uri "example.com" "/a/../b" Nothing) (req (set ":path" "/a/../b" base)) )
  , ( "RFC 3986 s3.3: pchar includes \":\" and \"@\" and sub-delims -- /a:b@c;d=e,f!$&'()*+ is a valid path"
    , targetIs (uri "example.com" "/a:b@c;d=e,f!$&'()*+" Nothing) (req (set ":path" "/a:b@c;d=e,f!$&'()*+" base)) )
  , ( "RFC 9113 s8.3.1: \"an OPTIONS request for an http or https URI that does not include a path component; these MUST include a :path pseudo-header field with a value of *\" -- OPTIONS * is the asterisk target"
    , targetIs TargetAsterisk (req (set ":method" "OPTIONS" (set ":path" "*" base))) )
  , ( "RFC 9110 s7.1: \"These forms MUST NOT be used with other methods\" -- :path * with GET is rejected"
    , isLeft (req (set ":path" "*" base)) )
  , ( "RFC 9110 s7.1 / RFC 9112 s3.2 (\"Recipients of an invalid request-line SHOULD respond with ... 400\") -- POLICY: :path * with GET is Refused AsteriskNotOptions"
    , refusedWith AsteriskNotOptions (req (set ":path" "*" base)) )
  , ( "RFC 9110 s7.1: :path * with POST is rejected"
    , isLeft (req (set ":method" "POST" (set ":path" "*" base))) )
  , ( "RFC 9112 s3.2.4: \"asterisk-form = *\" -- \"*?x\" is not asterisk-form nor absolute-path: malformed"
    , isMalformed (req (set ":method" "OPTIONS" (set ":path" "*?x" base))) )
  , ( "RFC 9112 s3.2.4: \"**\" is neither form: malformed"
    , isMalformed (req (set ":method" "OPTIONS" (set ":path" "**" base))) )
  , ( "RFC 9110 s9.3.7: \"If the request target is not an asterisk, the OPTIONS request applies to ... the target resource\" -- OPTIONS / is an ordinary target"
    , targetIs (uri "example.com" "/" Nothing) (req (set ":method" "OPTIONS" base)) )
  , ( "RFC 9110 s9.3.2: HEAD with an ordinary target is accepted"
    , targetIs (uri "example.com" "/" Nothing) (req (set ":method" "HEAD" base)) )
  , ( "RFC 9110 s4.1: absolute-path allows empty segments -- /a//b is a valid path"
    , targetIs (uri "example.com" "/a//b" Nothing) (req (set ":path" "/a//b" base)) )
  , ( "RFC 9110 s4.1: a trailing slash is a valid empty final segment -- /a/ is valid"
    , targetIs (uri "example.com" "/a/" Nothing) (req (set ":path" "/a/" base)) )
  ]

------------------------------------------------------------------------
-- :authority and Host

authorityTests :: [(String, Bool)]
authorityTests =
  [ ( "RFC 9114 s4.3.1: \"If these fields are present, they MUST NOT be empty\"; RFC 9110 s4.2.2: \"A recipient that processes such a URI reference MUST reject it as invalid\" -- empty :authority is rejected"
    , isLeft (req (set ":authority" "" base)) )
  , ( "RFC 9113 s8.3: an empty :authority is an invalid pseudo-header value: malformed"
    , isMalformed (req (set ":authority" "" base)) )
  , ( "RFC 9113 s8.3 (API): empty :authority is InvalidAuthority AuthorityEmptyHost"
    , malformedWith (InvalidAuthority AuthorityEmptyHost) (req (set ":authority" "" base)) )
  , ( "RFC 9113 s8.3.1: \":authority MUST NOT include the deprecated userinfo subcomponent\" -- user@example.com is malformed"
    , isMalformed (req (set ":authority" "user@example.com" base)) )
  , ( "RFC 9113 s8.3.1 (API): userinfo in :authority is InvalidAuthority AuthorityHasUserinfo"
    , malformedWith (InvalidAuthority AuthorityHasUserinfo) (req (set ":authority" "user:pw@example.com" base)) )
  , ( "RFC 9113 s8.3.1: an empty userinfo \"@example.com\" is still a userinfo subcomponent: malformed"
    , isMalformed (req (set ":authority" "@example.com" base)) )
  , ( "RFC 9110 s7.2: \"Host = uri-host [ : port ]\" -- example.com:8080 has port 8080"
    , authorityIs (Authority (hostOf "example.com") (Just 8080)) (req (set ":authority" "example.com:8080" base)) )
  , ( "RFC 3986 s3.2.3: \"port = *DIGIT\" and RFC 9110 s4.2.2: \"If the port subcomponent is empty or not given, TCP port 443 ... is the default\" -- example.com: has no port"
    , authorityIs (Authority (hostOf "example.com") Nothing) (req (set ":authority" "example.com:" base)) )
  , ( "RFC 9110 s4.2.3: omitting a default port is a normalization any component MAY perform -- POLICY: the API keeps example.com:443 as port 443"
    , authorityIs (Authority (hostOf "example.com") (Just 443)) (req (set ":authority" "example.com:443" base)) )
  , ( "RFC 3986 s3.2.3: \"port = *DIGIT\" allows 99999, but the API rejects ports above 65535 \"since they cannot identify a TCP or UDP port\" -- POLICY: rejected"
    , isLeft (req (set ":authority" "example.com:99999" base)) )
  , ( "RFC 3986 s3.2.3: \"port = *DIGIT\" -- example.com:abc is not an authority: malformed"
    , isMalformed (req (set ":authority" "example.com:abc" base)) )
  , ( "RFC 3986 s3.2: a second colon outside an IP-literal is not an authority -- example.com:80:80 is malformed"
    , isMalformed (req (set ":authority" "example.com:80:80" base)) )
  , ( "RFC 3986 s3.2.2: \"The host subcomponent is case-insensitive ... producers and normalizers should use lowercase\" -- EXAMPLE.COM is the same host as example.com"
    , authorityIs (auth "example.com") (req (set ":authority" "EXAMPLE.COM" base)) )
  , ( "RFC 3986 s3.2.2: \"IP-literal = [ ( IPv6address / IPvFuture ) ]\" -- [::1] is the IPv6 host ::1"
    , authorityIs (Authority (HostIPv6 (IPv6 0 1)) Nothing) (req (set ":authority" "[::1]" base)) )
  , ( "RFC 3986 s3.2.2/3.2.3: [::1]:8443 is ::1 with port 8443"
    , authorityIs (Authority (HostIPv6 (IPv6 0 1)) (Just 8443)) (req (set ":authority" "[::1]:8443" base)) )
  , ( "RFC 3986 s3.2.2: an unclosed IP-literal \"[::1\" is not a host: malformed"
    , isMalformed (req (set ":authority" "[::1" base)) )
  , ( "RFC 3986 s3.2.2: \"::1\" without brackets is not a host (reg-name has no colon): malformed"
    , isMalformed (req (set ":authority" "::1" base)) )
  , ( "RFC 3986 s3.2.2: \"IPv4address = dec-octet . dec-octet . dec-octet . dec-octet\" -- 127.0.0.1 is the IPv4 host 0x7f000001"
    , authorityIs (Authority (HostIPv4 0x7f000001) Nothing) (req (set ":authority" "127.0.0.1" base)) )
  , ( "RFC 3986 s3.2.2: \"[::ffff:127.0.0.1]\" (IPv4-mapped, ls32 as IPv4address) is an IPv6 host"
    , authorityIs (Authority (HostIPv6 (IPv6 0 0xffff7f000001)) Nothing) (req (set ":authority" "[::ffff:127.0.0.1]" base)) )
  , ( "RFC 3986 s3.2.2: \"reg-name = *( unreserved / pct-encoded / sub-delims )\" -- SP is not allowed: malformed"
    , isMalformed (req (set ":authority" "exa mple.com" base)) )
  , ( "RFC 3986 s3.2.2: \"/\" is not allowed in a host or port -- example.com/ is malformed"
    , isMalformed (req (set ":authority" "example.com/" base)) )
  , ( "RFC 9113 s8.2.1: an :authority with leading SP is malformed"
    , isMalformed (req (set ":authority" " example.com" base)) )
  , ( "RFC 3986 s3.2.2: \"1.2.3\" does not match IPv4address, so it is a reg-name and accepted under AnyRegName"
    , authorityIs (Authority (hostOf "1.2.3") Nothing) (req (set ":authority" "1.2.3" base)) )
  , ( "RFC 3986 s3.2.2: \"256.1.1.1\" is not an IPv4address (dec-octet is 0-255) but is a valid reg-name: accepted under AnyRegName"
    , authorityIs (Authority (hostOf "256.1.1.1") Nothing) (req (set ":authority" "256.1.1.1" base)) )
  , ( "RFC 3986 s3.2.2: \"the application should return an appropriate error for address mechanism not supported\" -- an IPvFuture host [v1.abc] is rejected"
    , isLeft (req (set ":authority" "[v1.abc]" base)) )
  , ( "RFC 3986 s3.2.2 (API: \"IPvFuture never is\" accepted) -- POLICY: [v1.abc] is Refused UnsupportedIPvFuture"
    , refusedWith UnsupportedIPvFuture (req (set ":authority" "[v1.abc]" base)) )
  -- :authority absent
  , ( "RFC 9114 s4.3.1: \"the request MUST contain either an :authority pseudo-header field or a Host header field\"; RFC 9112 s3.3: \"the server can reject the request\" -- neither, with no default: rejected"
    , isLeft (req (without ":authority" base)) )
  , ( "RFC 9112 s3.2: \"A server MUST respond with a 400 (Bad Request) status code to any HTTP/1.1 request message that lacks a Host header field\" -- POLICY: no authority is Refused 400 NoAuthority"
    , refused 400 NoAuthority (req (without ":authority" base)) )
  , ( "RFC 9112 s3.3: \"An empty authority is replaced with the configured default\" -- POLICY: no :authority and no Host uses the default authority"
    , authorityIs (auth "default.example") (reqWith ctx { contextDefaultAuthority = Just (auth "default.example") } (without ":authority" base)) )
  , ( "RFC 9113 s8.3.1: \"MUST NOT use the Host header field to determine the target URI if :authority is present\" -- with :authority, the default is not used"
    , authorityIs (auth "example.com") (reqWith ctx { contextDefaultAuthority = Just (auth "default.example") } base) )
  , ( "RFC 9114 s4.3.1: \"either an :authority pseudo-header field or a Host header field\" -- Host alone supplies the authority"
    , authorityIs (auth "example.org") (req (without ":authority" base ++ [("host", "example.org")])) )
  , ( "RFC 9112 s3.3: a Host header field is used before any configured default -- Host alone is not overridden by the default"
    , authorityIs (auth "example.org") (reqWith ctx { contextDefaultAuthority = Just (auth "default.example") } (without ":authority" base ++ [("host", "example.org")])) )
  , ( "RFC 9110 s7.2 / API (\"Host ... has been folded into the target\"): when Host supplies the authority it does not also appear among the header fields"
    , fieldsAre [] (req (without ":authority" base ++ [("host", "example.org")])) )
  , ( "RFC 9113 s8.3.1: \"Clients MUST NOT generate a request with a Host header field that differs from the :authority\" -- an equal Host is accepted"
    , isRight (req (base ++ [("host", "example.com")])) )
  , ( "API: Host is folded into the target -- with :authority and an equal Host, Host is removed from the header fields"
    , fieldsAre [("accept", "*/*")] (req (base ++ [("host", "example.com"), ("accept", "*/*")])) )
  , ( "RFC 9113 s8.3.1: \"A server SHOULD treat a request as malformed if it contains a Host header field that identifies an entity that differs from the entity in the :authority\""
    , isMalformed (req (base ++ [("host", "other.example")])) )
  , ( "RFC 9113 s8.3.1 (API): differing Host is HostDiffersFromAuthority"
    , malformedWith HostDiffersFromAuthority (req (base ++ [("host", "other.example")])) )
  , ( "RFC 9113 s8.3.1: \"The values of fields need to be normalized to compare them\" -- Host EXAMPLE.COM agrees with :authority example.com"
    , isRight (req (base ++ [("host", "EXAMPLE.COM")])) )
  , ( "RFC 9113 s8.3.1: a Host with a different port identifies a different entity -- example.com:8080 vs example.com is malformed"
    , isMalformed (req (base ++ [("host", "example.com:8080")])) )
  , ( "RFC 9113 s8.3.1: Host [::1] vs :authority [0:0:0:0:0:0:0:1] are the same address after normalization: accepted"
    , isRight (req (set ":authority" "[0:0:0:0:0:0:0:1]" base ++ [("host", "[::1]")])) )
  , ( "RFC 9112 s3.2: \"MUST respond with a 400 ... to any request message that contains more than one Host header field line\" -- two Host lines without :authority: rejected"
    , isLeft (req (without ":authority" base ++ [("host", "example.org"), ("host", "example.org")])) )
  , ( "RFC 9112 s3.2 -- POLICY (the HTTP/1.1 answer): two Host lines are Refused 400 RepeatedHost"
    , refused 400 RepeatedHost (req (without ":authority" base ++ [("host", "example.org"), ("host", "example.org")])) )
  , ( "RFC 9112 s3.2: \"MUST respond with a 400 ... a Host header field with an invalid field value\" -- Host \"exa mple\" without :authority: rejected"
    , isLeft (req (without ":authority" base ++ [("host", "exa mple")])) )
  , ( "RFC 9112 s3.2 -- POLICY: an invalid Host is Refused 400 InvalidHost"
    , refused 400 (InvalidHost AuthorityInvalidHost) (req (without ":authority" base ++ [("host", "exa mple")])) )
  , ( "RFC 9112 s3.2: Host with userinfo is invalid (Host = uri-host [ : port ]) -- rejected"
    , isLeft (req (without ":authority" base ++ [("host", "u@example.org")])) )
  , ( "RFC 9114 s4.3.1: \"If these fields are present, they MUST NOT be empty\" -- an empty Host without :authority and no default is rejected"
    , isLeft (req (without ":authority" base ++ [("host", "")])) )
  , ( "RFC 9110 s7.2: a Host with a port supplies the port -- Host example.org:8080"
    , authorityIs (Authority (hostOf "example.org") (Just 8080)) (req (without ":authority" base ++ [("host", "example.org:8080")])) )
  , ( "RFC 9110 s7.2: Host may be an IP-literal -- Host [::1]:8080"
    , authorityIs (Authority (HostIPv6 (IPv6 0 1)) (Just 8080)) (req (without ":authority" base ++ [("host", "[::1]:8080")])) )
  ]

------------------------------------------------------------------------
-- Field validity (RFC 9113 s8.2.1, RFC 9114 s4.2, RFC 9110 s5.1, s5.5)

fieldValidityTests :: [(String, Bool)]
fieldValidityTests =
  [ ( "RFC 9113 s8.2.1: \"A field name MUST NOT contain characters in the ranges ... 0x41-0x5a\" -- X-Foo is malformed"
    , isMalformed (req (base ++ [("X-Foo", "1")])) )
  , ( "RFC 9113 s8.2.1 (API): an uppercase name is BadFieldName with the name"
    , malformedWith (BadFieldName "X-Foo") (req (base ++ [("X-Foo", "1")])) )
  , ( "RFC 9114 s4.2: \"A request or response containing uppercase characters in field names MUST be treated as malformed\" -- a single uppercase letter"
    , isMalformed (req (base ++ [("accepT", "1")])) )
  , ( "RFC 9113 s8.2.1: \"MUST NOT contain ... 0x00-0x20\" -- a name with SP is malformed"
    , isMalformed (req (base ++ [("x foo", "1")])) )
  , ( "RFC 9113 s8.2.1: \"MUST NOT contain ... 0x00-0x20\" -- a name with HTAB is malformed"
    , isMalformed (req (base ++ [("x\tfoo", "1")])) )
  , ( "RFC 9113 s8.2.1: \"field names MUST NOT include a colon\" (except pseudo-headers) -- x:foo is malformed"
    , isMalformed (req (base ++ [("x:foo", "1")])) )
  , ( "RFC 9113 s8.2.1: \"MUST NOT contain ... 0x7f-0xff\" -- a name with DEL is malformed"
    , isMalformed (req (base ++ [("x\x7f", "1")])) )
  , ( "RFC 9113 s8.2.1: \"MUST NOT contain ... 0x7f-0xff\" -- a name with 0x80 is malformed"
    , isMalformed (req (base ++ [("x\x80", "1")])) )
  , ( "RFC 9110 s5.1: \"field-name = token\", token = 1*tchar -- an empty name is malformed"
    , isMalformed (req (base ++ [("", "1")])) )
  , ( "RFC 9113 s8.2.1: \"SHOULD validate field names ... according to ... Section 5.1 of [HTTP]\" -- \"(\" is not a tchar: x(y) is malformed"
    , isMalformed (req (base ++ [("x(y)", "1")])) )
  , ( "RFC 9110 s5.6.2: DQUOTE is a delimiter, not a tchar -- a name with DQUOTE is malformed"
    , isMalformed (req (base ++ [("x\"y", "1")])) )
  , ( "RFC 9110 s5.6.2: \"/\" is a delimiter, not a tchar -- x/y is malformed"
    , isMalformed (req (base ++ [("x/y", "1")])) )
  , ( "RFC 9110 s5.6.2: \"tchar = ! # $ % & ' * + - . ^ _ ` | ~ DIGIT ALPHA\" -- a name of only those symbols is a valid token"
    , fieldsAre [("!#$%&'*+-.^_`|~09az", "1")] (req (base ++ [("!#$%&'*+-.^_`|~09az", "1")])) )
  -- values
  , ( "RFC 9113 s8.2.1: \"A field value MUST NOT contain the zero value (ASCII NUL, 0x00)\" -- malformed"
    , isMalformed (req (base ++ [("x-foo", "a\0b")])) )
  , ( "RFC 9113 s8.2.1 (API): a bad value is BadFieldValue with the field's name"
    , malformedWith (BadFieldValue "x-foo") (req (base ++ [("x-foo", "a\0b")])) )
  , ( "RFC 9113 s8.2.1: \"MUST NOT contain ... line feed (ASCII LF, 0x0a)\" -- malformed"
    , isMalformed (req (base ++ [("x-foo", "a\nb")])) )
  , ( "RFC 9113 s8.2.1: \"MUST NOT contain ... carriage return (ASCII CR, 0x0d)\" -- malformed"
    , isMalformed (req (base ++ [("x-foo", "a\rb")])) )
  , ( "RFC 9113 s8.2.1: CR LF inside a value (a smuggled field line) is malformed"
    , isMalformed (req (base ++ [("x-foo", "a\r\nx-bar: b")])) )
  , ( "RFC 9110 s5.5: \"Field values containing other CTL characters are also invalid\"; RFC 9113 s8.2.1 SHOULD validate per s5.5 -- 0x01 in a value is malformed"
    , isMalformed (req (base ++ [("x-foo", "a\x01" <> "b")])) )
  , ( "RFC 9110 s5.5: \"field-vchar = VCHAR / obs-text\"; DEL is neither -- 0x7f in a value is malformed (SHOULD)"
    , isMalformed (req (base ++ [("x-foo", "a\x7f" <> "b")])) )
  , ( "RFC 9110 s5.5: \"field-content = field-vchar [ 1*( SP / HTAB / field-vchar ) field-vchar ]\" -- HTAB between visible characters is valid"
    , fieldsAre [("x-foo", "a\tb")] (req (base ++ [("x-foo", "a\tb")])) )
  , ( "RFC 9110 s5.5: \"obs-text = %x80-FF\" is field-vchar -- 0x80 in a value is valid"
    , fieldsAre [("x-foo", "a\x80" <> "b")] (req (base ++ [("x-foo", "a\x80" <> "b")])) )
  , ( "RFC 9110 s5.5: \"field-value = *field-content\" -- an empty value is valid and kept"
    , fieldsAre [("x-empty", "")] (req (base ++ [("x-empty", "")])) )
  , ( "RFC 9110 s5.5: SP between visible characters is valid"
    , fieldsAre [("x-foo", "a b")] (req (base ++ [("x-foo", "a b")])) )
  -- Changed to follow a recorded decision (docs/http2-core-design.md,
  -- D11, revisited 2026-12-17 with the user): whitespace around a
  -- regular field's value is removed, a deviation from RFC 9113 Section
  -- 8.2.1 for HTTP/2 and RFC 9110 Section 5.5's removal for HTTP/3. The
  -- reviewer expected malformed.
  , ( "POLICY (D11): RFC 9113 s8.2.1's whitespace -- a regular field value with leading SP is stripped"
    , fieldsAre [("x-foo", "a")] (req (base ++ [("x-foo", " a")])) )
  , ( "POLICY (D11): a regular field value with trailing SP is stripped"
    , fieldsAre [("x-foo", "a")] (req (base ++ [("x-foo", "a ")])) )
  , ( "POLICY (D11): a regular field value with leading HTAB is stripped"
    , fieldsAre [("x-foo", "a")] (req (base ++ [("x-foo", "\ta")])) )
  , ( "POLICY (D11): a value that is only whitespace is stripped to empty"
    , fieldsAre [("x-foo", "")] (req (base ++ [("x-foo", " ")])) )
  -- order
  , ( "RFC 9110 s5.3: \"a proxy MUST NOT change the order of these field line values when forwarding\" -- the order of header fields is preserved"
    , fieldsAre [("b", "1"), ("a", "2"), ("c", "3")] (req (base ++ [("b", "1"), ("a", "2"), ("c", "3")])) )
  , ( "RFC 9110 s5.3: the order of field lines with the same name is preserved"
    , fieldsAre [("x", "1"), ("x", "2"), ("x", "3")] (req (base ++ [("x", "1"), ("x", "2"), ("x", "3")])) )
  , ( "RFC 9110 s5.2: repeated field lines are kept as separate lines, not combined"
    , (lookupAll (fn "x") . controlFields <$> req (base ++ [("x", "1"), ("x", "2")])) == Right [fv "1", fv "2"] )
  ]

------------------------------------------------------------------------
-- Connection-specific fields (RFC 9113 s8.2.2, RFC 9114 s4.2)

connectionFieldTests :: [(String, Bool)]
connectionFieldTests =
  [ ( "RFC 9113 s8.2.2: \"Any message containing connection-specific header fields MUST be treated as malformed\" -- Connection"
    , isMalformed (req (base ++ [("connection", "close")])) )
  , ( "RFC 9113 s8.2.2 (API): Connection is ConnectionSpecificField \"connection\""
    , malformedWith (ConnectionSpecificField "connection") (req (base ++ [("connection", "close")])) )
  , ( "RFC 9113 s8.2.2: \"This includes ... Proxy-Connection, Keep-Alive, Transfer-Encoding, and Upgrade\" -- Keep-Alive is malformed"
    , isMalformed (req (base ++ [("keep-alive", "timeout=5")])) )
  , ( "RFC 9113 s8.2.2: Proxy-Connection is malformed"
    , isMalformed (req (base ++ [("proxy-connection", "keep-alive")])) )
  , ( "RFC 9113 s8.2.2: Transfer-Encoding is malformed (\"The chunked transfer encoding ... cannot be used in HTTP/2\", s8.1)"
    , isMalformed (req (base ++ [("transfer-encoding", "chunked")])) )
  , ( "RFC 9113 s8.2.2: Upgrade is malformed"
    , isMalformed (req (base ++ [("upgrade", "h2c")])) )
  , ( "RFC 9113 s8.2.2: an empty Connection value is still a connection-specific field: malformed"
    , isMalformed (req (base ++ [("connection", "")])) )
  , ( "RFC 9113 s8.2.2: \"The only exception to this is the TE header field, which MAY be present in an HTTP/2 request\" -- TE: trailers is accepted"
    , isRight (req (base ++ [("te", "trailers")])) )
  , ( "RFC 9110 s6.5.1: \"the keyword trailers in the TE header field ... indicates that the client is willing to accept trailer fields\" -- controlAcceptsTrailers is True"
    , trailersAre True (req (base ++ [("te", "trailers")])) )
  , ( "RFC 9110 s7.6.1: TE is a connection-specific field, interpreted by the protocol layer -- TE does not reach the header fields"
    , fieldsAre [] (req (base ++ [("te", "trailers")])) )
  , ( "RFC 9113 s8.2.2: \"when it is, it MUST NOT contain any value other than trailers\" -- TE: gzip is malformed"
    , isMalformed (req (base ++ [("te", "gzip")])) )
  , ( "RFC 9113 s8.2.2 (API): TE with another value is TENotTrailers"
    , malformedWith TENotTrailers (req (base ++ [("te", "gzip")])) )
  , ( "RFC 9113 s8.2.2: \"MUST NOT contain any value other than trailers\" -- TE: trailers, gzip is malformed"
    , isMalformed (req (base ++ [("te", "trailers, gzip")])) )
  , ( "RFC 9113 s8.2.2: TE: gzip, trailers is malformed"
    , isMalformed (req (base ++ [("te", "gzip, trailers")])) )
  , ( "RFC 9113 s8.2.2: TE: trailers;q=0.5 -- \"trailers\" takes no weight in t-codings (RFC 9110 s10.1.4), so this is a value other than trailers: malformed"
    , isMalformed (req (base ++ [("te", "trailers;q=0.5")])) )
  , ( "RFC 9113 s8.2.2: TE: chunked is malformed"
    , isMalformed (req (base ++ [("te", "chunked")])) )
  ]

------------------------------------------------------------------------
-- Content-Length (RFC 9110 s8.6, RFC 9112 s6.3, RFC 9113 s8.1.1)

contentLengthTests :: [(String, Bool)]
contentLengthTests =
  [ ( "RFC 9110 s8.6: \"Content-Length = 1*DIGIT\" -- content-length: 10 declares 10"
    , lengthIs (Just 10) (req (base ++ [("content-length", "10")])) )
  , ( "API (RFC 9113 s8.1.1: the protocol layer matches it against DATA): Content-Length does not reach the header fields"
    , fieldsAre [] (req (base ++ [("content-length", "10")])) )
  , ( "RFC 9110 s8.6: \"Any Content-Length field value greater than or equal to zero is valid\" -- 0 is a declared length of 0"
    , lengthIs (Just 0) (req (base ++ [("content-length", "0")])) )
  , ( "RFC 9110 s8.6: \"1*DIGIT\" allows leading zeros -- 007 is 7"
    , lengthIs (Just 7) (req (base ++ [("content-length", "007")])) )
  , ( "RFC 9112 s6.3: \"an invalid Content-Length header field ... If this is a request message, the server MUST respond with a 400\" -- abc is rejected"
    , isLeft (req (base ++ [("content-length", "abc")])) )
  , ( "RFC 9113 s8.2.1 note: \"Field values that are not valid according to the definition of the corresponding field do not cause a request to be malformed\" -- POLICY: an invalid Content-Length is a refusal, not a malformation"
    , refused 400 InvalidContentLength (req (base ++ [("content-length", "abc")])) )
  , ( "RFC 9110 s8.6: \"1*DIGIT\" has no sign -- -1 is invalid: rejected"
    , isLeft (req (base ++ [("content-length", "-1")])) )
  , ( "RFC 9110 s8.6: \"1*DIGIT\" has no sign -- +5 is invalid: rejected"
    , isLeft (req (base ++ [("content-length", "+5")])) )
  , ( "RFC 9110 s8.6: \"1*DIGIT\" needs at least one digit -- an empty Content-Length is invalid: rejected"
    , isLeft (req (base ++ [("content-length", "")])) )
  , ( "RFC 9110 s8.6: 0x10 is not 1*DIGIT: rejected"
    , isLeft (req (base ++ [("content-length", "0x10")])) )
  , ( "RFC 9110 s8.6: \"1 0\" is not 1*DIGIT: rejected"
    , isLeft (req (base ++ [("content-length", "1 0")])) )
  , ( "RFC 9110 s8.6: \"1.0\" is not 1*DIGIT: rejected"
    , isLeft (req (base ++ [("content-length", "1.0")])) )
  , ( "RFC 9112 s6.3: \"multiple Content-Length header fields having differing field values ... the server MUST respond with a 400\" -- 5 and 6 are rejected"
    , isLeft (req (base ++ [("content-length", "5"), ("content-length", "6")])) )
  , ( "RFC 9112 s6.3: \"the same decimal value ... MUST either reject the message as invalid or replace the duplicated field values with a single valid Content-Length\" -- POLICY: 5 and 5 are accepted as 5"
    , lengthIs (Just 5) (req (base ++ [("content-length", "5"), ("content-length", "5")])) )
  , ( "RFC 9112 s6.3: \"a single Content-Length header field having an invalid value containing a list of identical decimal values (e.g., Content-Length: 42, 42)\" -- POLICY: 5, 5 is accepted as 5"
    , lengthIs (Just 5) (req (base ++ [("content-length", "5, 5")])) )
  , ( "RFC 9112 s6.3: a list of differing values \"5, 6\" is rejected"
    , isLeft (req (base ++ [("content-length", "5, 6")])) )
  , ( "API: \"5, 05\" is the same number 5 -- POLICY: accepted as 5"
    , lengthIs (Just 5) (req (base ++ [("content-length", "5, 05")])) )
  , ( "API: a trailing empty element \"5,\" is not what a sender may generate -- POLICY: rejected"
    , isLeft (req (base ++ [("content-length", "5,")])) )
  , ( "RFC 9110 s8.6: \"a recipient MUST anticipate potentially large decimal numerals and prevent parsing errors due to integer conversion overflows\" -- 2^64 is rejected rather than wrapped"
    , isLeft (req (base ++ [("content-length", "18446744073709551616")])) )
  , ( "RFC 9110 s8.6: a 30-digit length is rejected rather than wrapped"
    , isLeft (req (base ++ [("content-length", "123456789012345678901234567890")])) )
  , ( "RFC 9110 s8.6: 2^64-1 fits 64 bits and is accepted"
    , lengthIs (Just 18446744073709551615) (req (base ++ [("content-length", "18446744073709551615")])) )
  , ( "RFC 9110 s8.6: a large value such as 2^40 is a valid length"
    , lengthIs (Just 1099511627776) (req (base ++ [("content-length", "1099511627776")])) )
  ]

------------------------------------------------------------------------
-- CONNECT (RFC 9113 s8.5, RFC 9114 s4.4, RFC 9110 s9.3.6)

connectBase :: [(ByteString, ByteString)]
connectBase = [(":method", "CONNECT"), (":authority", "example.com:443")]

connectTests :: [(String, Bool)]
connectTests =
  [ ( "RFC 9113 s8.5: \":method ... CONNECT; :scheme and :path ... MUST be omitted; :authority contains the host and port\" -- a conforming CONNECT is accepted"
    , isRight (req connectBase) )
  , ( "RFC 9110 s7.1: \"For CONNECT, the request target is the host name and port number of the tunnel destination\" -- the target is TargetConnect example.com 443"
    , targetIs (TargetConnect (hostOf "example.com") 443) (req connectBase) )
  , ( "RFC 9113 s8.5: the method is CONNECT"
    , methodIs CONNECT (req connectBase) )
  , ( "RFC 9113 s8.5: \"The :scheme and :path pseudo-header fields MUST be omitted ... A CONNECT request that does not conform to these restrictions is malformed\" -- with :scheme"
    , isMalformed (req ((":scheme", "https") : connectBase)) )
  , ( "RFC 9113 s8.5 (API): CONNECT with :scheme is ConnectWithSchemeOrPath"
    , malformedWith ConnectWithSchemeOrPath (req ((":scheme", "https") : connectBase)) )
  , ( "RFC 9113 s8.5: CONNECT with :path is malformed"
    , isMalformed (req ((":path", "/") : connectBase)) )
  , ( "RFC 9113 s8.5: CONNECT with both :scheme and :path is malformed"
    , isMalformed (req ([(":scheme", "https"), (":path", "/")] ++ connectBase)) )
  , ( "RFC 9113 s8.5: \"The :authority pseudo-header field contains the host and port to connect to\" -- CONNECT without :authority does not conform: rejected"
    , isLeft (req [(":method", "CONNECT")]) )
  , ( "RFC 9113 s8.5: CONNECT without :authority is malformed"
    , isMalformed (req [(":method", "CONNECT")]) )
  , ( "RFC 9110 s9.3.6: \"A server MUST reject a CONNECT request that targets an empty or invalid port number\" -- no port: rejected"
    , isLeft (req (set ":authority" "example.com" connectBase)) )
  , ( "RFC 9110 s9.3.6: \"typically by responding with a 400 (Bad Request)\" -- POLICY: CONNECT without a port is Refused 400 MissingConnectPort"
    , refused 400 MissingConnectPort (req (set ":authority" "example.com" connectBase)) )
  , ( "RFC 9110 s9.3.6: \"empty or invalid port number\" -- an empty port example.com: is rejected"
    , isLeft (req (set ":authority" "example.com:" connectBase)) )
  , ( "RFC 9110 s9.3.6: port 0 cannot be connected to (API: \"port 0 cannot be connected to\") -- POLICY: rejected"
    , isLeft (req (set ":authority" "example.com:0" connectBase)) )
  , ( "RFC 9110 s9.3.6: an invalid port 65536 is rejected"
    , isLeft (req (set ":authority" "example.com:65536" connectBase)) )
  , ( "RFC 9110 s9.3.6: an invalid port \"abc\" is rejected"
    , isLeft (req (set ":authority" "example.com:abc" connectBase)) )
  , ( "RFC 9113 s8.3.1: \":authority MUST NOT include the deprecated userinfo subcomponent\" -- CONNECT with userinfo is malformed"
    , isMalformed (req (set ":authority" "u@example.com:443" connectBase)) )
  , ( "RFC 9110 s4.2.1: an empty host is rejected -- CONNECT with :authority \"\" is malformed"
    , isMalformed (req (set ":authority" "" connectBase)) )
  , ( "RFC 9112 s3.2.3: \"authority-form = uri-host : port\" -- an IPv6 literal with port, [::1]:443"
    , targetIs (TargetConnect (HostIPv6 (IPv6 0 1)) 443) (req (set ":authority" "[::1]:443" connectBase)) )
  , ( "RFC 9112 s3.2.3: an IPv4 address with port, 127.0.0.1:443"
    , targetIs (TargetConnect (HostIPv4 0x7f000001) 443) (req (set ":authority" "127.0.0.1:443" connectBase)) )
  , ( "RFC 9112 s3.2.3: the port 65535 is valid"
    , targetIs (TargetConnect (hostOf "example.com") 65535) (req (set ":authority" "example.com:65535" connectBase)) )
  , ( "RFC 9110 s9.3.6: a CONNECT to a different port, example.com:25, is well formed (restricting ports is for the proxy, a SHOULD)"
    , targetIs (TargetConnect (hostOf "example.com") 25) (req (set ":authority" "example.com:25" connectBase)) )
  , ( "RFC 9113 s8.5: regular header fields on a CONNECT are kept"
    , fieldsAre [("proxy-authorization", "basic aGVsbG86d29ybGQ=")] (req (connectBase ++ [("proxy-authorization", "basic aGVsbG86d29ybGQ=")])) )
  , ( "RFC 9113 s8.2.2: connection-specific fields are malformed on CONNECT too"
    , isMalformed (req (connectBase ++ [("connection", "close")])) )
  , ( "RFC 9113 s8.3: an uppercase name is malformed on CONNECT too"
    , isMalformed (req (connectBase ++ [("Proxy-Authorization", "x")])) )
  , ( "RFC 9113 s8.5: CONNECT :authority with an IPvFuture literal cannot be tunnelled by this server (RFC 3986 s3.2.2: \"address mechanism not supported\") -- rejected"
    , isLeft (req (set ":authority" "[v1.abc]:443" connectBase)) )
  ]

------------------------------------------------------------------------
-- Field names with underscores (POLICY: RFC 9110 s5.6.2 makes "_" a tchar)

underscoreTests :: [(String, Bool)]
underscoreTests =
  [ ( "RFC 9110 s5.6.2: \"_\" is a tchar, so x_custom is a valid field name -- AllowUnderscores keeps it"
    , fieldsAre [("x_custom", "v")] (requestFromFields AllowUnderscores ctx (base ++ [("x_custom", "v")])) )
  , ( "RFC 9110 s5.6.2 -- POLICY (API: \"removed from the request\"): DropUnderscores removes x_custom"
    , fieldsAre [] (requestFromFields DropUnderscores ctx (base ++ [("x_custom", "v")])) )
  , ( "POLICY: DropUnderscores keeps fields without underscores"
    , fieldsAre [("x-custom", "v")] (requestFromFields DropUnderscores ctx (base ++ [("x_custom", "v"), ("x-custom", "v")])) )
  , ( "POLICY (API: \"the request answered with 400\"): RefuseUnderscores rejects x_custom"
    , isLeft (requestFromFields RefuseUnderscores ctx (base ++ [("x_custom", "v")])) )
  , ( "POLICY: RefuseUnderscores is Refused 400 UnderscoreFieldName with the name"
    , refused 400 (UnderscoreFieldName "x_custom") (requestFromFields RefuseUnderscores ctx (base ++ [("x_custom", "v")])) )
  , ( "POLICY: RefuseUnderscores accepts a request with no underscored names"
    , isRight (requestFromFields RefuseUnderscores ctx (base ++ [("x-custom", "v")])) )
  , ( "POLICY (API: \"Transfer_Encoding is not Transfer-Encoding to it\"): transfer_encoding is an ordinary field under AllowUnderscores, not connection-specific"
    , fieldsAre [("transfer_encoding", "chunked")] (requestFromFields AllowUnderscores ctx (base ++ [("transfer_encoding", "chunked")])) )
  , ( "POLICY: content_length is not Content-Length -- it does not set the declared length"
    , lengthIs Nothing (requestFromFields AllowUnderscores ctx (base ++ [("content_length", "5")])) )
  , ( "POLICY: content_length is dropped under DropUnderscores"
    , fieldsAre [] (requestFromFields DropUnderscores ctx (base ++ [("content_length", "5")])) )
  , ( "POLICY: a leading underscore counts (_x is dropped under DropUnderscores)"
    , fieldsAre [] (requestFromFields DropUnderscores ctx (base ++ [("_x", "v")])) )
  , ( "POLICY: RefuseUnderscores names the first underscored field"
    , refusedWith (UnderscoreFieldName "a_1") (requestFromFields RefuseUnderscores ctx (base ++ [("a_1", "v"), ("b_2", "v")])) )
  , ( "RFC 9113 s8.2.1: an uppercase underscored name is malformed under every policy (malformation before refusal)"
    , isMalformed (requestFromFields DropUnderscores ctx (base ++ [("X_Custom", "v")])) )
  ]

------------------------------------------------------------------------
-- Cookie (RFC 9113 s8.2.3, RFC 9114 s4.2.1)

cookieTests :: [(String, Bool)]
cookieTests =
  [ ( "RFC 9113 s8.2.3: \"If there are multiple Cookie header fields after decompression, these MUST be concatenated into a single octet string using the two-octet delimiter of 0x3b, 0x20\" -- two lines"
    , (lookupAll hCookie . controlFields <$> req (base ++ [("cookie", "a=b"), ("cookie", "c=d")])) == Right [fv "a=b; c=d"] )
  , ( "RFC 9113 s8.2.3: three Cookie lines become one, in order"
    , (lookupAll hCookie . controlFields <$> req (base ++ [("cookie", "a=b"), ("cookie", "c=d"), ("cookie", "e=f")])) == Right [fv "a=b; c=d; e=f"] )
  , ( "RFC 9113 s8.2.3: a single Cookie line is unchanged"
    , (lookupAll hCookie . controlFields <$> req (base ++ [("cookie", "a=b; c=d")])) == Right [fv "a=b; c=d"] )
  , ( "RFC 9113 s8.2.3: Cookie lines separated by other fields are still concatenated"
    , (lookupAll hCookie . controlFields <$> req (base ++ [("cookie", "a=b"), ("accept", "*/*"), ("cookie", "c=d")])) == Right [fv "a=b; c=d"] )
  , ( "RFC 9113 s8.2.3: other repeated fields are not joined with \"; \""
    , (lookupAll (fn "accept") . controlFields <$> req (base ++ [("accept", "a"), ("accept", "b")])) == Right [fv "a", fv "b"] )
  ]
  where hCookie = fn "cookie"

------------------------------------------------------------------------
-- HostNames through the context

hostNamesContextTests :: [(String, Bool)]
hostNamesContextTests =
  [ ( "API (POLICY): under HostNamesOnly a percent-encoded name ho%40st is refused"
    , isLeft (reqWith only (set ":authority" "ho%40st" base)) )
  , ( "API (\"A name refused is answered with 400\") -- POLICY: RefusedHostName with status 400"
    , refused 400 RefusedHostName (reqWith only (set ":authority" "ho%40st" base)) )
  , ( "RFC 1123 s2.1 host name: example.com is accepted under HostNamesOnly"
    , isRight (reqWith only base) )
  , ( "API (POLICY): my_service is accepted under HostNamesOnly"
    , isRight (reqWith only (set ":authority" "my_service" base)) )
  , ( "API: \"IP addresses are always accepted\" -- 127.0.0.1 under HostNamesOnly"
    , isRight (reqWith only (set ":authority" "127.0.0.1" base)) )
  , ( "API: \"IP addresses are always accepted\" -- [::1] under HostNamesOnly"
    , isRight (reqWith only (set ":authority" "[::1]" base)) )
  , ( "RFC 1123 s2.1 discussion: \"a valid host name can never have the dotted-decimal form\" -- POLICY: 2130706433 is refused under HostNamesOnly"
    , isLeft (reqWith only (set ":authority" "2130706433" base)) )
  , ( "POLICY: 0x7f.0.0.1 is refused under NoNumericLookalikes"
    , refusedWith RefusedHostName (reqWith noLook (set ":authority" "0x7f.0.0.1" base)) )
  , ( "POLICY: ho%40st is accepted under NoNumericLookalikes"
    , isRight (reqWith noLook (set ":authority" "ho%40st" base)) )
  , ( "RFC 3986 s3.2.2: 2130706433 is a valid reg-name -- accepted under AnyRegName"
    , isRight (req (set ":authority" "2130706433" base)) )
  , ( "API: the policy applies to Host as well as :authority -- Host ho%40st under HostNamesOnly is refused"
    , refusedWith RefusedHostName (reqWith only (without ":authority" base ++ [("host", "ho%40st")])) )
  , ( "POLICY: a name with an empty label a..b is refused under HostNamesOnly"
    , isLeft (reqWith only (set ":authority" "a..b" base)) )
  , ( "POLICY: a label starting with a hyphen is refused under HostNamesOnly"
    , isLeft (reqWith only (set ":authority" "-a.example" base)) )
  , ( "POLICY: an IPvFuture is refused with its own reason under every policy, not RefusedHostName"
    , refusedWith UnsupportedIPvFuture (reqWith only (set ":authority" "[v1.abc]" base)) )
  ]
  where
    only = ctx { contextHostNames = HostNamesOnly }
    noLook = ctx { contextHostNames = NoNumericLookalikes }

------------------------------------------------------------------------
-- Trailers (RFC 9113 s8.1, s8.3; RFC 9114 s4.3)

trailerTests :: [(String, Bool)]
trailerTests =
  [ ( "RFC 9113 s8.1: a trailer section of ordinary fields is accepted"
    , (rawFields <$> trailersFromFields [("x-checksum", "abc")]) == Right [("x-checksum", "abc")] )
  , ( "RFC 9113 s8.1: an empty trailer section is accepted"
    , (rawFields <$> trailersFromFields []) == Right [] )
  , ( "RFC 9110 s5.3: trailer field order is preserved"
    , (rawFields <$> trailersFromFields [("b", "1"), ("a", "2")]) == Right [("b", "1"), ("a", "2")] )
  , ( "RFC 9113 s8.1: \"Trailers MUST NOT include pseudo-header fields ... MUST treat the request or response as malformed\" -- :method in trailers"
    , isLeft (trailersFromFields [(":method", "GET")]) )
  , ( "RFC 9113 s8.1 (API): a pseudo-header in trailers is PseudoHeaderInTrailers with its name"
    , trailersFromFields [(":method", "GET")] == Left (PseudoHeaderInTrailers ":method") )
  , ( "RFC 9113 s8.3: \"Pseudo-header fields MUST NOT appear in a trailer section\" -- :status in trailers"
    , isLeft (trailersFromFields [(":status", "200")]) )
  , ( "RFC 9113 s8.3: an undefined pseudo-header in trailers is still malformed"
    , isLeft (trailersFromFields [(":foo", "x")]) )
  , ( "RFC 9113 s8.3: a pseudo-header after a regular trailer field is malformed"
    , isLeft (trailersFromFields [("a", "1"), (":path", "/")]) )
  , ( "RFC 9113 s8.2.1: uppercase names are malformed in trailers too"
    , isLeft (trailersFromFields [("X-Checksum", "abc")]) )
  , ( "RFC 9113 s8.2.1: a NUL in a trailer value is malformed"
    , isLeft (trailersFromFields [("x", "a\0b")]) )
  , ( "RFC 9113 s8.2.1: a CR in a trailer value is malformed"
    , isLeft (trailersFromFields [("x", "a\rb")]) )
  , ( "RFC 9113 s8.2.1: a colon in a trailer field name is malformed"
    , isLeft (trailersFromFields [("x:y", "a")]) )
  , ( "RFC 9113 s8.2.1: an empty trailer field name is malformed"
    , isLeft (trailersFromFields [("", "a")]) )
  -- Changed to follow a recorded decision (docs/http2-core-design.md,
  -- D11, revisited 2026-12-17 with the user): whitespace around a
  -- regular field's value is removed, a deviation from RFC 9113 Section
  -- 8.2.1 for HTTP/2 and RFC 9110 Section 5.5's removal for HTTP/3. The
  -- reviewer expected malformed.
  , ( "POLICY (D11): a trailer value with leading SP is stripped"
    , fmap rawFields (trailersFromFields [("x", " a")]) == Right [("x", "a")] )
  , ( "RFC 9113 s8.2.2: \"Any message containing connection-specific header fields MUST be treated as malformed\" -- Transfer-Encoding in trailers"
    , isLeft (trailersFromFields [("transfer-encoding", "chunked")]) )
  , ( "RFC 9113 s8.2.2: Connection in trailers is malformed"
    , isLeft (trailersFromFields [("connection", "close")]) )
  , ( "RFC 9113 s8.2.2: Upgrade in trailers is malformed"
    , isLeft (trailersFromFields [("upgrade", "x")]) )
  , ( "RFC 9113 s8.2.2: Keep-Alive in trailers is malformed"
    , isLeft (trailersFromFields [("keep-alive", "x")]) )
  , ( "RFC 9110 s6.5.1: \"fields ... that describe message framing\" cannot be processed in trailers -- POLICY (API): Content-Length in trailers is refused"
    , trailersFromFields [("content-length", "5")] == Left (FramingFieldInTrailers "content-length") )
  , ( "RFC 9110 s7.6.1 lists TE as connection-specific; RFC 9113 s8.2.2's exception is for the request header section -- POLICY (API): TE in trailers is rejected"
    , isLeft (trailersFromFields [("te", "trailers")]) )
  , ( "RFC 9110 s5.5: HTAB inside a trailer value is valid"
    , (rawFields <$> trailersFromFields [("x", "a\tb")]) == Right [("x", "a\tb")] )
  , ( "RFC 9110 s5.5: an empty trailer value is valid"
    , (rawFields <$> trailersFromFields [("x", "")]) == Right [("x", "")] )
  , ( "RFC 9110 s5.6.2: \"_\" is a tchar -- trailersFromFields takes no underscore policy and keeps x_y"
    , (rawFields <$> trailersFromFields [("x_y", "1")]) == Right [("x_y", "1")] )
  ]

------------------------------------------------------------------------
-- Responses (RFC 9113 s8.3.2, s8.2; RFC 9114 s4.3.2)

responseTests :: [(String, Bool)]
responseTests =
  [ ( "RFC 9113 s8.3.2: \"a single :status pseudo-header field ... MUST be included in all responses\" -- 200 with no fields"
    , responseToFields OK emptyFields == [(":status", "200")] )
  , ( "RFC 9110 s15: \"The status code is a three-digit integer code\" -- 404 is \"404\""
    , responseToFields NotFound emptyFields == [(":status", "404")] )
  , ( "RFC 9113 s8.3.2: \"including interim responses\" -- :status 100"
    , responseToFields Continue emptyFields == [(":status", "100")] )
  , ( "RFC 9113 s8.3: \"All pseudo-header fields MUST appear in a field block before all regular field lines\" -- :status comes first"
    , take 1 (responseToFields OK (mkFields [("content-type", "text/plain")])) == [(":status", "200")] )
  , ( "RFC 9110 s5.3: header fields follow in their order"
    , responseToFields OK (mkFields [("b", "1"), ("a", "2")]) == [(":status", "200"), ("b", "1"), ("a", "2")] )
  , ( "RFC 9113 s8.2: \"Field names MUST be converted to lowercase when constructing an HTTP/2 message\" -- no name has an uppercase letter"
    , all (B.all (\c -> c < 0x41 || c > 0x5a) . fst) (responseToFields OK (mkFields [("content-type", "text/plain"), ("etag", "\"x\"")])) )
  , ( "RFC 9113 s8.3: \"Endpoints MUST NOT generate pseudo-header fields other than those defined\" -- only :status starts with a colon"
    , filter (B.isPrefixOf ":" . fst) (responseToFields OK (mkFields [("a", "1")])) == [(":status", "200")] )
  , ( "RFC 9110 s5.3: repeated Set-Cookie lines stay separate and in order"
    , responseToFields OK (mkFields [("set-cookie", "a=1"), ("set-cookie", "b=2")]) == [(":status", "200"), ("set-cookie", "a=1"), ("set-cookie", "b=2")] )
  , ( "RFC 9113 s8.3.2: a 5xx status is rendered as three digits"
    , responseToFields InternalServerError emptyFields == [(":status", "500")] )
  , ( "RFC 9113 s8.1: \"Trailers MUST NOT include pseudo-header fields\" -- trailersToFields emits none"
    , trailersToFields (mkFields [("x-checksum", "abc")]) == [("x-checksum", "abc")] )
  , ( "RFC 9113 s8.1: an empty trailer section is an empty field list"
    , trailersToFields emptyFields == [] )
  , ( "RFC 9110 s5.3: trailer field order is preserved"
    , trailersToFields (mkFields [("b", "1"), ("a", "2")]) == [("b", "1"), ("a", "2")] )
  ]

------------------------------------------------------------------------
-- 2. Structured Fields (RFC 9651)

sfTopLevelTests :: [(String, Bool)]
sfTopLevelTests =
  [ ( "RFC 9651 s4.2 step 2: \"Discard any leading SP characters from input_string\" -- \"  1\" is the Integer 1"
    , parseItem "  1" == Just (Item (int 1) []) )
  , ( "RFC 9651 s4.2 step 6: trailing SP is discarded -- \"1  \" is the Integer 1"
    , parseItem "1  " == Just (Item (int 1) []) )
  , ( "RFC 9651 s4.2 step 2: only SP, not HTAB, is discarded at the start -- \"\\t1\" fails"
    , isNothing (parseItem "\t1") )
  , ( "RFC 9651 s4.2 step 6: only SP is discarded at the end -- \"1\\t\" fails"
    , isNothing (parseItem "1\t") )
  , ( "RFC 9651 s4.2 step 7: \"If input_string is not empty, fail parsing\" -- \"1 x\" fails"
    , isNothing (parseItem "1 x") )
  , ( "RFC 9651 s4.2 step 7: trailing garbage after a list fails -- \"a, b c\""
    , isNothing (parseList "a, b c") )
  , ( "RFC 9651 s4.2: \"which is empty if that field is not present\" and s4.2.1 step 3 -- an empty List value is the empty List"
    , parseList "" == Just [] )
  , ( "RFC 9651 s4.2.2 step 3: \"return dictionary (which is empty)\" -- an empty Dictionary value is the empty Dictionary"
    , parseDictionary "" == Just [] )
  , ( "RFC 9651 s4.2.3.1 step 8: \"the item type is unrecognized; fail parsing\" -- an empty Item value fails"
    , isNothing (parseItem "") )
  , ( "RFC 9651 s4.2: a value of only SP is an empty List"
    , parseList "   " == Just [] )
  , ( "RFC 9651 s4.2 step 1: \"Convert input_bytes into an ASCII string; if conversion fails, fail parsing\" -- a non-ASCII octet in a token position fails"
    , isNothing (parseItem "\xc3\xbc") )
  , ( "RFC 9651 s4.2: \"parsers MUST combine all field lines ... into one comma-separated field-value\" -- combineFieldLines joins two lines with a comma"
    , combineFieldLines ["a", "b"] `elem` ["a,b", "a, b"] )
  , ( "RFC 9110 s5.2: a single line is its own value"
    , combineFieldLines ["a=1"] == "a=1" )
  , ( "RFC 9651 s4.2: a field with no lines is empty"
    , combineFieldLines [] == "" )
  , ( "RFC 9651 s3.1: \"Example-List: sugar, tea\" + \"Example-List: rum\" are equivalent to one line -- combined lines parse as one List"
    , parseList (combineFieldLines ["sugar, tea", "rum"]) == Just [item (tok "sugar"), item (tok "tea"), item (tok "rum")] )
  , ( "RFC 9651 s3.2: \"Example-Dict: foo=1\" + \"Example-Dict: bar=2\" are equivalent to one line"
    , parseDictionary (combineFieldLines ["foo=1", "bar=2"]) == Just [("foo", item (int 1)), ("bar", item (int 2))] )
  , ( "RFC 9651 s4.2: \"Tokens, Integers, Decimals, and Byte Sequences cannot be split across multiple field lines because the inserted commas will cause parsing to fail\" -- an Item split over two lines fails"
    , isNothing (parseItem (combineFieldLines ["12", "34"])) )
  , ( "RFC 9651 s4.2 / RFC 9110 s5.2: an empty field line combined with another gives a leading comma, which the List algorithm fails on"
    , isNothing (parseList (combineFieldLines ["", "a"])) )
  ]

sfListTests :: [(String, Bool)]
sfListTests =
  [ ( "RFC 9651 s4.2.1: \"a, b\" is two Tokens"
    , parseList "a, b" == Just [item (tok "a"), item (tok "b")] )
  , ( "RFC 9651 s4.2.1 step 2.2/2.5: OWS around the comma is optional -- \"a,b\""
    , parseList "a,b" == Just [item (tok "a"), item (tok "b")] )
  , ( "RFC 9651 s4.2.1: \"Discard any leading OWS\" includes HTAB -- \"a\\t,\\tb\""
    , parseList "a\t,\tb" == Just [item (tok "a"), item (tok "b")] )
  , ( "RFC 9651 s4.2.1 step 2.6: \"If input_string is empty, there is a trailing comma; fail parsing\" -- \"a,\""
    , isNothing (parseList "a,") )
  , ( "RFC 9651 s4.2.1 step 2.6: trailing comma then SP fails -- \"a, \""
    , isNothing (parseList "a, ") )
  , ( "RFC 9651 s4.2.1: an empty member \"a,,b\" fails (the second comma is not an Item)"
    , isNothing (parseList "a,,b") )
  , ( "RFC 9651 s4.2.1: a leading comma \",a\" fails"
    , isNothing (parseList ",a") )
  , ( "RFC 9651 s4.2.1 step 2.4: members must be separated by a comma -- \"a b\" fails"
    , isNothing (parseList "a b") )
  , ( "RFC 9651 s4.2.1: a single member"
    , parseList "a" == Just [item (tok "a")] )
  , ( "RFC 9651 s4.2.1: members of mixed types"
    , parseList "1, \"s\", t, :AQ==:, ?1, @1, %\"d\"" == Just [item (int 1), item (SFString "s"), item (tok "t"), item (SFByteSequence "\x01"), item (SFBoolean True), item (SFDate 1), item (SFDisplayString "d")] )
  , ( "RFC 9651 s4.2.1.2: \"(1 2)\" is an Inner List of two Integers"
    , parseList "(1 2)" == Just [InnerList [Item (int 1) [], Item (int 2) []] []] )
  , ( "RFC 9651 s4.2.1.2 step 3.1: \"Discard any leading SP characters\" -- several SP between members, \"(1   2)\""
    , parseList "(1   2)" == Just [InnerList [Item (int 1) [], Item (int 2) []] []] )
  , ( "RFC 9651 s4.2.1.2: SP after \"(\" and before \")\" are allowed -- \"( 1 2 )\""
    , parseList "( 1 2 )" == Just [InnerList [Item (int 1) [], Item (int 2) []] []] )
  , ( "RFC 9651 s3.1.1: \"the last member in this example is an empty Inner List\" -- \"()\""
    , parseList "()" == Just [InnerList [] []] )
  , ( "RFC 9651 s4.2.1.2 step 3.5: \"If the first character of input_string is not SP or ), fail parsing\" -- HTAB between members, \"(1\\t2)\""
    , isNothing (parseList "(1\t2)") )
  , ( "RFC 9651 s4.2.1.2 step 3.5: a comma inside an Inner List fails -- \"(1, 2)\""
    , isNothing (parseList "(1, 2)") )
  , ( "RFC 9651 s4.2.1.2 step 4: \"The end of the Inner List was not found; fail parsing\" -- \"(1 2\""
    , isNothing (parseList "(1 2") )
  , ( "RFC 9651 s4.2.1.2 step 3.2.2: Parameters follow the closing parenthesis -- \"(1 2);a=1\""
    , parseList "(1 2);a=1" == Just [InnerList [Item (int 1) [], Item (int 2) []] [("a", int 1)]] )
  , ( "RFC 9651 s3.1.1: \"(foo; a=1;b=2);lvl=5\" -- Parameters on an inner Item and on the Inner List"
    , parseList "(\"foo\"; a=1;b=2);lvl=5, (\"bar\" \"baz\");lvl=1" == Just [InnerList [Item (SFString "foo") [("a", int 1), ("b", int 2)]] [("lvl", int 5)], InnerList [Item (SFString "bar") [], Item (SFString "baz") []] [("lvl", int 1)]] )
  , ( "RFC 9651 s4.2.1.2 step 3.3: an Inner List member must be an Item, so a nested Inner List \"((1))\" fails"
    , isNothing (parseList "((1))") )
  , ( "RFC 9651 s4.2.1.2 step 1: a stray \")\" at top level fails -- \"1)\""
    , isNothing (parseList "1)") )
  , ( "RFC 9651 s3.1.1: \"(\"foo\" \"bar\"), (\"baz\"), (\"bat\" \"one\"), ()\""
    , parseList "(\"foo\" \"bar\"), (\"baz\"), (\"bat\" \"one\"), ()" == Just [InnerList [Item (SFString "foo") [], Item (SFString "bar") []] [], InnerList [Item (SFString "baz") []] [], InnerList [Item (SFString "bat") [], Item (SFString "one") []] [], InnerList [] []] )
  , ( "RFC 9651 s3.1.2: \"abc;a=1;b=2; cde_456, (ghi;jk=4 l);q=\"9\";r=w\""
    , parseList "abc;a=1;b=2; cde_456, (ghi;jk=4 l);q=\"9\";r=w" == Just [itemP (tok "abc") [("a", int 1), ("b", int 2), ("cde_456", SFBoolean True)], InnerList [Item (tok "ghi") [("jk", int 4)], Item (tok "l") []] [("q", SFString "9"), ("r", tok "w")]] )
  ]

sfDictionaryTests :: [(String, Bool)]
sfDictionaryTests =
  [ ( "RFC 9651 s4.2.2: \"a=1, b=2\""
    , parseDictionary "a=1, b=2" == Just [("a", item (int 1)), ("b", item (int 2))] )
  , ( "RFC 9651 s4.2.2 step 2.3: \"Otherwise: Let value be Boolean true\" -- \"a, b\" are both true"
    , parseDictionary "a, b" == Just [("a", item (SFBoolean True)), ("b", item (SFBoolean True))] )
  , ( "RFC 9651 s3.2: \"a=?0, b, c; foo=bar\" -- here both b and c are true, c with a parameter"
    , parseDictionary "a=?0, b, c; foo=bar" == Just [("a", item (SFBoolean False)), ("b", item (SFBoolean True)), ("c", itemP (SFBoolean True) [("foo", tok "bar")])] )
  , ( "RFC 9651 s4.2.2 step 2.4: \"If dictionary already contains a key this_key ..., overwrite its value with member\" -- \"a=1, a=2\" is a=2"
    , parseDictionary "a=1, a=2" == Just [("a", item (int 2))] )
  , ( "RFC 9651 s4.2.2 step 2.4: the overwritten key keeps its original position -- \"a=1, b, a=3\""
    , parseDictionary "a=1, b, a=3" == Just [("a", item (int 3)), ("b", item (SFBoolean True))] )
  , ( "RFC 9651 s3.2: \"rating=1.5, feelings=(joy sadness)\" -- an Inner List value"
    , parseDictionary "rating=1.5, feelings=(joy sadness)" == Just [("rating", item (dec (3 % 2))), ("feelings", InnerList [Item (tok "joy") [], Item (tok "sadness") []] [])] )
  , ( "RFC 9651 s3.2: \"a=(1 2), b=3, c=4;aa=bb, d=(5 6);valid\""
    , parseDictionary "a=(1 2), b=3, c=4;aa=bb, d=(5 6);valid" == Just [("a", InnerList [Item (int 1) [], Item (int 2) []] []), ("b", item (int 3)), ("c", itemP (int 4) [("aa", tok "bb")]), ("d", InnerList [Item (int 5) [], Item (int 6) []] [("valid", SFBoolean True)])] )
  , ( "RFC 9651 s4.2.3.3 step 1: \"If the first character of input_string is not lcalpha or *, fail parsing\" -- an uppercase key \"A=1\" fails"
    , isNothing (parseDictionary "A=1") )
  , ( "RFC 9651 s4.2.3.3 step 1: a key starting with a digit \"1a=1\" fails"
    , isNothing (parseDictionary "1a=1") )
  , ( "RFC 9651 s4.2.3.3: a key may start with \"*\""
    , parseDictionary "*=1" == Just [("*", item (int 1))] )
  , ( "RFC 9651 s4.2.3.3 step 3.1: key characters are \"lcalpha, DIGIT, _, -, ., or *\" -- \"a_b-c.d*e1=1\""
    , parseDictionary "a_b-c.d*e1=1" == Just [("a_b-c.d*e1", item (int 1))] )
  , ( "RFC 9651 s4.2.2 step 2.2: after \"=\" an Item or Inner List must follow -- \"a=\" fails"
    , isNothing (parseDictionary "a=") )
  , ( "RFC 9651 s4.2.2 step 2.10: \"there is a trailing comma; fail parsing\" -- \"a=1,\""
    , isNothing (parseDictionary "a=1,") )
  , ( "RFC 9651 s4.2.2 step 2.8: members must be separated by a comma -- \"a=1 b=2\" fails"
    , isNothing (parseDictionary "a=1 b=2") )
  , ( "RFC 9651 s4.2.2: \"a==1\" fails (the bare item after \"=\" would start with \"=\")"
    , isNothing (parseDictionary "a==1") )
  , ( "RFC 9651 s4.2.2: an empty key \"=1\" fails"
    , isNothing (parseDictionary "=1") )
  , ( "RFC 9651 s4.2.2: a key with uppercase in the middle \"aB=1\" stops the key at \"a\" and then fails on \"B\""
    , isNothing (parseDictionary "aB=1") )
  , ( "RFC 9651 s4.2.2 step 2.6: OWS before the comma -- \"a=1 , b=2\""
    , parseDictionary "a=1 , b=2" == Just [("a", item (int 1)), ("b", item (int 2))] )
  , ( "RFC 9651 s4.2.2: a Dictionary value may be a String with a comma inside -- \"a=\"x,y\"\""
    , parseDictionary "a=\"x,y\"" == Just [("a", item (SFString "x,y"))] )
  , ( "RFC 9651 s3.2: dictionaryMember finds a member by key"
    , dictionaryMember "b" [("a", item (int 1)), ("b", item (int 2))] == Just (item (int 2)) )
  , ( "RFC 9651 s3.2: dictionaryMember is Nothing for an absent key"
    , isNothing (dictionaryMember "c" [("a", item (int 1))]) )
  , ( "RFC 9651 s4.2.2: a Dictionary of 'en=\"Applepie\", da=:w4ZibGV0w6ZydGU=:' (s3.2 example)"
    , parseDictionary "en=\"Applepie\", da=:w4ZibGV0w6ZydGU=:" == Just [("en", item (SFString "Applepie")), ("da", item (SFByteSequence "\xc3\x86\x62\x6c\x65\x74\xc3\xa6\x72\x74\x65"))] )
  ]

sfParameterTests :: [(String, Bool)]
sfParameterTests =
  [ ( "RFC 9651 s4.2.3.2: \"1;a=1;b\" -- a=1 and b true"
    , paramsOf "1;a=1;b" == Just [("a", int 1), ("b", SFBoolean True)] )
  , ( "RFC 9651 s4.2.3.2 step 3: \"Discard any leading SP characters\" after \";\" -- \"1; a=1\""
    , paramsOf "1; a=1" == Just [("a", int 1)] )
  , ( "RFC 9651 s4.2.3.2 step 1: SP before \";\" ends the parameters, so \"1 ;a=1\" leaves \";a=1\" unparsed and fails"
    , isNothing (parseItem "1 ;a=1") )
  , ( "RFC 9651 s4.2.3.2 step 7: \"If parameters already contains a key param_key, overwrite its value\" -- \"1;a=1;a=2\""
    , paramsOf "1;a=1;a=2" == Just [("a", int 2)] )
  , ( "RFC 9651 s4.2.3.2 step 7: an overwritten parameter keeps its first position -- \"1;a=1;b=2;a=3\""
    , paramsOf "1;a=1;b=2;a=3" == Just [("a", int 3), ("b", int 2)] )
  , ( "RFC 9651 s4.2.3.2 step 4: a \";\" with no key fails -- \"1;\""
    , isNothing (parseItem "1;") )
  , ( "RFC 9651 s4.2.3.3: an uppercase parameter key fails -- \"1;A=1\""
    , isNothing (parseItem "1;A=1") )
  , ( "RFC 9651 s4.2.3.2 step 6.2: the value after \"=\" is a bare Item; SP there fails -- \"1;a= 1\""
    , isNothing (parseItem "1;a= 1") )
  , ( "RFC 9651 s4.2.3.2 step 6.2: a parameter value is a bare item: an Inner List \"1;a=(1)\" fails"
    , isNothing (parseItem "1;a=(1)") )
  , ( "RFC 9651 s3.1.2: \"the b parameter here is false\" -- \"1; a; b=?0\""
    , paramsOf "1; a; b=?0" == Just [("a", SFBoolean True), ("b", SFBoolean False)] )
  , ( "RFC 9651 s3.1.2: \"parsers are still required to correctly handle the true value when it appears in a parameter\" -- \"1;a=?1\""
    , paramsOf "1;a=?1" == Just [("a", SFBoolean True)] )
  , ( "RFC 9651 s3.1.2: parameter by key -- parameter \"a\" of \"1;a=1;b=2\""
    , (parameter "b" =<< paramsOf "1;a=1;b=2") == Just (int 2) )
  , ( "RFC 9651 s3.1.2: parameter is Nothing for an absent key"
    , isNothing (parameter "c" =<< paramsOf "1;a=1") )
  , ( "RFC 9651 s4.2.3.2: a parameter value may be of any bare type -- \"1;s=\"x\";t=y;b=:AQ==:;d=@1;f=1.5;ds=%\"z\"\""
    , paramsOf "1;s=\"x\";t=y;b=:AQ==:;d=@1;f=1.5;ds=%\"z\"" == Just [("s", SFString "x"), ("t", tok "y"), ("b", SFByteSequence "\x01"), ("d", SFDate 1), ("f", dec (3 % 2)), ("ds", SFDisplayString "z")] )
  , ( "RFC 9651 s4.2.3.2: a parameter key of \"*\""
    , paramsOf "1;*" == Just [("*", SFBoolean True)] )
  , ( "RFC 9651 s4.2.3.2: a parameter key with a dot and hyphen \"1;a.b-c=1\""
    , paramsOf "1;a.b-c=1" == Just [("a.b-c", int 1)] )
  ]

sfNumberTests :: [(String, Bool)]
sfNumberTests =
  [ ( "RFC 9651 s4.2.4: \"0\" is the Integer 0"
    , bareOf "0" == Just (int 0) )
  , ( "RFC 9651 s4.2.4 step 4: \"-0\" is 0 (sign applied to zero)"
    , bareOf "-0" == Just (int 0) )
  , ( "RFC 9651 s4.2.4: \"-5\" is -5"
    , bareOf "-5" == Just (int (-5)) )
  , ( "RFC 9651 s3.3.1: \"up to fifteen digits, signed\" -- 999999999999999 parses"
    , bareOf "999999999999999" == Just (int 999999999999999) )
  , ( "RFC 9651 s3.3.1: -999999999999999 parses"
    , bareOf "-999999999999999" == Just (int (-999999999999999)) )
  , ( "RFC 9651 s4.2.4 step 7.5: \"If type is integer and input_number contains more than 15 characters, fail parsing\" -- 16 digits"
    , isNothing (bareOf "1000000000000000") )
  , ( "RFC 9651 s4.2.4 step 7.5: 16 digits with a sign fails"
    , isNothing (bareOf "-1000000000000000") )
  , ( "RFC 9651 s3.3.1: \"leading zeros ... may not be preserved\" -- \"0002\" is 2"
    , bareOf "0002" == Just (int 2) )
  , ( "RFC 9651 s4.2.4 step 5: \"If input_string is empty, there is an empty integer; fail parsing\" -- \"-\""
    , isNothing (bareOf "-") )
  , ( "RFC 9651 s4.2.4 step 6: \"If the first character of input_string is not a DIGIT, fail parsing\" -- \"-a\""
    , isNothing (bareOf "-a") )
  , ( "RFC 9651 s4.2.3.1: \"+1\" is not a recognized item (no leading plus)"
    , isNothing (bareOf "+1") )
  , ( "RFC 9651 s4.2.4: \"1a\" leaves \"a\" unparsed and fails at the top level"
    , isNothing (bareOf "1a") )
  , ( "RFC 9651 s3.3.1: commas \"are not valid in the wire format\" -- \"1,000\" as an Item fails"
    , isNothing (bareOf "1,000") )
  , ( "RFC 9651 s4.2.4: \"1.5\" is the Decimal 1.5"
    , bareOf "1.5" == Just (dec (3 % 2)) )
  , ( "RFC 9651 s4.2.4 step 9.1: \"If the final character of input_number is ., fail parsing\" -- \"1.\""
    , isNothing (bareOf "1.") )
  , ( "RFC 9651 s4.2.4 step 9.2: \"If the number of characters after . in input_number is greater than three, fail parsing\" -- \"1.2345\""
    , isNothing (bareOf "1.2345") )
  , ( "RFC 9651 s4.2.4: three fractional digits are allowed -- \"1.234\""
    , bareOf "1.234" == Just (dec (1234 % 1000)) )
  , ( "RFC 9651 s4.2.3.1: \".5\" does not start with \"-\" or a DIGIT: fails"
    , isNothing (bareOf ".5") )
  , ( "RFC 9651 s4.2.4: \"-1.5\" is -1.5"
    , bareOf "-1.5" == Just (dec (-3 % 2)) )
  , ( "RFC 9651 s3.3.2: \"The integer component has at most 12 digits\" -- 123456789012.345 parses"
    , bareOf "123456789012.345" == Just (dec (123456789012345 % 1000)) )
  , ( "RFC 9651 s4.2.4 step 7.3.1: \"If input_number contains more than 12 characters, fail parsing\" -- 13 integer digits before the point"
    , isNothing (bareOf "1234567890123.0") )
  , ( "RFC 9651 s4.2.4 step 7.6: \"If type is decimal and input_number contains more than 16 characters, fail parsing\" -- 12 digits . 4 digits"
    , isNothing (bareOf "123456789012.3456") )
  , ( "RFC 9651 s4.2.4: a second \".\" ends the number and fails at top level -- \"1.5.6\""
    , isNothing (bareOf "1.5.6") )
  , ( "RFC 9651 s3.3.2: \"trailing zeros ... may not be preserved\" -- \"1.50\" equals 1.5"
    , bareOf "1.50" == Just (dec (3 % 2)) )
  , ( "RFC 9651 s3.3.2: \"-0.0\" is zero"
    , bareOf "-0.0" == Just (dec 0) )
  , ( "RFC 9651 s4.2.4: \"0.001\" is 1/1000"
    , bareOf "0.001" == Just (dec (1 % 1000)) )
  , ( "RFC 9651 s4.2.4: an Integer and a Decimal of the same value are different types -- \"1\" is not the Decimal 1"
    , bareOf "1" /= Just (dec 1) )
  ]

sfStringTests :: [(String, Bool)]
sfStringTests =
  [ ( "RFC 9651 s4.2.5: \"\\\"abc\\\"\" is the String abc"
    , bareOf "\"abc\"" == Just (SFString "abc") )
  , ( "RFC 9651 s4.2.5: an empty String \"\\\"\\\"\""
    , bareOf "\"\"" == Just (SFString "") )
  , ( "RFC 9651 s4.2.5 step 4.2: a backslash escapes DQUOTE -- \"a\\\"b\" is a\"b"
    , bareOf "\"a\\\"b\"" == Just (SFString "a\"b") )
  , ( "RFC 9651 s4.2.5 step 4.2: a backslash escapes backslash"
    , bareOf "\"a\\\\b\"" == Just (SFString "a\\b") )
  , ( "RFC 9651 s4.2.5 step 4.2.3: \"If next_char is not DQUOTE or \\, fail parsing\" -- \\n"
    , isNothing (bareOf "\"a\\nb\"") )
  , ( "RFC 9651 s4.2.5 step 4.2.1: a backslash at the end of input fails"
    , isNothing (bareOf "\"a\\") )
  , ( "RFC 9651 s4.2.5 step 5: \"Reached the end of input_string without finding a closing DQUOTE; fail parsing\""
    , isNothing (bareOf "\"abc") )
  , ( "RFC 9651 s4.2.5: an escaped DQUOTE at the end leaves the String unterminated"
    , isNothing (bareOf "\"a\\\"") )
  , ( "RFC 9651 s4.2.5 step 4.4: \"if char is in the range %x00-1f or %x7f-ff ... fail parsing\" -- HTAB"
    , isNothing (bareOf "\"a\tb\"") )
  , ( "RFC 9651 s4.2.5 step 4.4: DEL (0x7f) fails"
    , isNothing (bareOf "\"a\x7f\"") )
  , ( "RFC 9651 s4.2.5 step 4.4: a non-ASCII octet fails"
    , isNothing (bareOf "\"a\xc3\xbc\"") )
  , ( "RFC 9651 s3.3.3: \"Strings are zero or more printable ASCII characters (i.e., the range %x20 to %x7E)\" -- SP and ~ are allowed"
    , bareOf "\" ~\"" == Just (SFString " ~") )
  , ( "RFC 9651 s3.3.3: \"single quotes do not delimit Strings\" -- 'abc' is not an Item (apostrophe is not a recognized first character)"
    , isNothing (bareOf "'abc'") )
  , ( "RFC 9651 s4.2.5: a comma inside a String is data"
    , bareOf "\"a, b\"" == Just (SFString "a, b") )
  , ( "RFC 9651 s4.2.5: a semicolon inside a String is data, not a parameter"
    , parseItem "\"a;b\"" == Just (Item (SFString "a;b") []) )
  ]

sfTokenTests :: [(String, Bool)]
sfTokenTests =
  [ ( "RFC 9651 s4.2.6: \"abc\" is a Token"
    , bareOf "abc" == Just (tok "abc") )
  , ( "RFC 9651 s4.2.6 step 1: a Token may start with \"*\""
    , bareOf "*abc" == Just (tok "*abc") )
  , ( "RFC 9651 s4.2.6: \"*\" alone is a Token"
    , bareOf "*" == Just (tok "*") )
  , ( "RFC 9651 s3.3.4: token characters are tchar \"plus the : and / characters\" -- \"a:b/c\""
    , bareOf "a:b/c" == Just (tok "a:b/c") )
  , ( "RFC 9651 s3.3.4: \"foo123/456\""
    , bareOf "foo123/456" == Just (tok "foo123/456") )
  , ( "RFC 9110 s5.6.2 tchar: \"a!#$%&'*+-.^_`|~\" is one Token"
    , bareOf "a!#$%&'*+-.^_`|~" == Just (tok "a!#$%&'*+-.^_`|~") )
  , ( "RFC 9651 s4.2.6: a Token may start with an uppercase ALPHA"
    , bareOf "Abc" == Just (tok "Abc") )
  , ( "RFC 9651 s4.2.3.1: \"_a\" is not a recognized item (first character must be ALPHA or *)"
    , isNothing (bareOf "_a") )
  , ( "RFC 9651 s4.2.3.1: \"1abc\" parses the Integer 1 and then fails on \"abc\""
    , isNothing (bareOf "1abc") )
  , ( "RFC 9651 s4.2.6 step 3.1: a Token stops at a character not in tchar/:// -- \"a,b\" as an Item fails at top level"
    , isNothing (bareOf "a,b") )
  , ( "RFC 9651 s4.2.6: a DQUOTE ends the Token and fails at top level -- a\"b"
    , isNothing (bareOf "a\"b") )
  , ( "RFC 9651 s4.2.6: \"(\" ends a Token -- \"a(b)\" fails"
    , isNothing (bareOf "a(b)") )
  , ( "RFC 9651 s4.2.6: a Token followed by Parameters -- \"abc;x\""
    , parseItem "abc;x" == Just (Item (tok "abc") [("x", SFBoolean True)]) )
  ]

sfByteSequenceTests :: [(String, Bool)]
sfByteSequenceTests =
  [ ( "RFC 9651 s4.2.7: \":aGVsbG8=:\" decodes to \"hello\""
    , bareOf ":aGVsbG8=:" == Just (SFByteSequence "hello") )
  , ( "RFC 9651 s4.2.7: \"parsers SHOULD NOT fail when = padding is not present\" -- \":aGVsbG8:\""
    , bareOf ":aGVsbG8:" == Just (SFByteSequence "hello") )
  , ( "RFC 9651 s4.2.7: \"::\" is the empty Byte Sequence"
    , bareOf "::" == Just (SFByteSequence "") )
  , ( "RFC 9651 s4.2.7 step 3: \"If there is not a : character before the end of input_string, fail parsing\" -- \":aGVsbG8\""
    , isNothing (bareOf ":aGVsbG8") )
  , ( "RFC 9651 s4.2.7 step 6: \"If b64_content contains a character not included in ALPHA, DIGIT, +, /, and =, fail parsing\" -- SP"
    , isNothing (bareOf ":aGVs bG8=:") )
  , ( "RFC 9651 s4.2.7 step 6: \"-\" (base64url) is not in the alphabet: fails"
    , isNothing (bareOf ":a-b:") )
  , ( "RFC 9651 s4.2.7 step 6: \"_\" is not in the alphabet: fails"
    , isNothing (bareOf ":a_b:") )
  , ( "RFC 9651 s4.2.7: \"parsers MUST fail ... on line feeds in encoded data\""
    , isNothing (bareOf ":aGVs\nbG8=:") )
  , ( "RFC 9651 s4.2.7: \"parsers SHOULD NOT fail when non-zero pad bits are present\" -- \":aGVsbG9=:\" (pad bits of 9 non-zero) decodes to hello"
    , bareOf ":aGVsbG9=:" == Just (SFByteSequence "hello") )
  , ( "RFC 4648 s4: three bytes need four characters -- \":AQID:\" is 01 02 03"
    , bareOf ":AQID:" == Just (SFByteSequence "\x01\x02\x03") )
  , ( "RFC 4648 s4: one byte is two characters and \"==\" -- \":AQ==:\" is 01"
    , bareOf ":AQ==:" == Just (SFByteSequence "\x01") )
  , ( "RFC 4648 s4: two bytes are three characters and \"=\" -- \":AQI=:\" is 01 02"
    , bareOf ":AQI=:" == Just (SFByteSequence "\x01\x02") )
  , ( "RFC 4648 s4: a single base64 character cannot encode a whole byte -- \":A:\" fails decoding"
    , isNothing (bareOf ":A:") )
  , ( "RFC 4648 s3.2 (API: \"= only at the end\") -- POLICY: padding in the middle \":a=b:\" fails"
    , isNothing (bareOf ":a=b:") )
  , ( "RFC 9651 s4.2.7: a Byte Sequence with Parameters -- \":AQ==:;a\""
    , parseItem ":AQ==:;a" == Just (Item (SFByteSequence "\x01") [("a", SFBoolean True)]) )
  , ( "RFC 9651 s3.3.5 example: \":cHJldGVuZCB0aGlzIGlzIGJpbmFyeSBjb250ZW50Lg==:\""
    , bareOf ":cHJldGVuZCB0aGlzIGlzIGJpbmFyeSBjb250ZW50Lg==:" == Just (SFByteSequence "pretend this is binary content.") )
  ]

sfBooleanDateTests :: [(String, Bool)]
sfBooleanDateTests =
  [ ( "RFC 9651 s4.2.8: \"?1\" is true"
    , bareOf "?1" == Just (SFBoolean True) )
  , ( "RFC 9651 s4.2.8: \"?0\" is false"
    , bareOf "?0" == Just (SFBoolean False) )
  , ( "RFC 9651 s4.2.8 step 5: \"No value has matched; fail parsing\" -- \"?2\""
    , isNothing (bareOf "?2") )
  , ( "RFC 9651 s4.2.8: \"?\" alone fails"
    , isNothing (bareOf "?") )
  , ( "RFC 9651 s4.2.8: \"?10\" is true followed by \"0\", which fails at top level"
    , isNothing (bareOf "?10") )
  , ( "RFC 9651 s4.2.8: \"?true\" fails"
    , isNothing (bareOf "?true") )
  , ( "RFC 9651 s4.2.9: \"@1659578233\" is a Date"
    , bareOf "@1659578233" == Just (SFDate 1659578233) )
  , ( "RFC 9651 s3.3.7: \"a (possibly negative) delta in seconds\" -- \"@-1\""
    , bareOf "@-1" == Just (SFDate (-1)) )
  , ( "RFC 9651 s4.2.9 step 4: \"If output_date is a Decimal, fail parsing\" -- \"@1.5\""
    , isNothing (bareOf "@1.5") )
  , ( "RFC 9651 s4.2.9: \"@\" alone fails (empty integer)"
    , isNothing (bareOf "@") )
  , ( "RFC 9651 s4.2.9: \"@a\" fails"
    , isNothing (bareOf "@a") )
  , ( "RFC 9651 s3.3.7: \"Parsers MUST support Dates whose values include all days in years 1 to 9999\" -- @-62135596800"
    , bareOf "@-62135596800" == Just (SFDate (-62135596800)) )
  , ( "RFC 9651 s3.3.7: @253402214400 (end of year 9999)"
    , bareOf "@253402214400" == Just (SFDate 253402214400) )
  , ( "RFC 9651 s4.2.9/4.2.4: a Date of 16 digits fails like an Integer"
    , isNothing (bareOf "@1000000000000000") )
  , ( "RFC 9651 s4.2.9: a Date with Parameters -- \"@1;a\""
    , parseItem "@1;a" == Just (Item (SFDate 1) [("a", SFBoolean True)]) )
  , ( "RFC 9651 s4.2.9: a Date and an Integer of the same value are different types"
    , bareOf "@1" /= Just (int 1) )
  ]

sfDisplayStringTests :: [(String, Bool)]
sfDisplayStringTests =
  [ ( "RFC 9651 s4.2.10: %\"abc\" is the Display String abc"
    , bareOf "%\"abc\"" == Just (SFDisplayString "abc") )
  , ( "RFC 9651 s3.3.8 example: %\"This is intended for display to %c3%bcsers.\""
    , bareOf "%\"This is intended for display to %c3%bcsers.\"" == Just (SFDisplayString "This is intended for display to \xc3\xbcsers.") )
  , ( "RFC 9651 s4.2.10 step 4.3.2: \"If octet_hex contains characters outside the range %x30-39 or %x61-66 (i.e., it is not in 0-9 or lowercase a-f), fail parsing\" -- uppercase %C3%BC"
    , isNothing (bareOf "%\"%C3%BC\"") )
  , ( "RFC 9651 s4.2.10 step 4.4.1: \"Fail parsing if decoding fails\" -- a truncated UTF-8 sequence %c3"
    , isNothing (bareOf "%\"%c3\"") )
  , ( "RFC 9651 s4.2.10 step 4.3.1: \"If there are not two characters, fail parsing\" -- %\"%\""
    , isNothing (bareOf "%\"%\"") )
  , ( "RFC 9651 s4.2.10 step 4.3.2: %zz fails"
    , isNothing (bareOf "%\"%zz\"") )
  , ( "RFC 9651 s4.2.10: %22 is a percent-encoded DQUOTE inside the value"
    , bareOf "%\"%22\"" == Just (SFDisplayString "\"") )
  , ( "RFC 9651 s4.2.10: %25 is a percent sign"
    , bareOf "%\"%25\"" == Just (SFDisplayString "%") )
  , ( "RFC 9651 s4.2.10 step 4.5: backslash is an ordinary character in a Display String (no escapes) -- %\"\\\" is one backslash"
    , bareOf "%\"\\\"" == Just (SFDisplayString "\\") )
  , ( "RFC 9651 s4.2.10 step 4.4: an unescaped DQUOTE ends the value; what follows fails at top level"
    , isNothing (bareOf "%\"a\"b\"") )
  , ( "RFC 9651 s4.2.10 step 4.2: a raw non-ASCII octet fails"
    , isNothing (bareOf "%\"a\x80\"") )
  , ( "RFC 9651 s4.2.10 step 4.2: a raw HTAB fails"
    , isNothing (bareOf "%\"a\tb\"") )
  , ( "RFC 9651 s4.2.10 step 4.4.1 / RFC 3629: a UTF-8 encoded surrogate %ed%a0%80 is not valid UTF-8: fails"
    , isNothing (bareOf "%\"%ed%a0%80\"") )
  , ( "RFC 3629: a code point above U+10FFFF (%f4%90%80%80) fails"
    , isNothing (bareOf "%\"%f4%90%80%80\"") )
  , ( "RFC 3629: an overlong encoding %c0%80 fails"
    , isNothing (bareOf "%\"%c0%80\"") )
  , ( "RFC 9651 s4.2.10 step 1: \"If the first two characters of input_string are not % followed by DQUOTE, fail parsing\" -- %abc"
    , isNothing (bareOf "%abc") )
  , ( "RFC 9651 s4.2.10 step 1: \"%\" alone fails"
    , isNothing (bareOf "%") )
  , ( "RFC 9651 s4.2.10 step 5: an unterminated Display String fails"
    , isNothing (bareOf "%\"abc") )
  , ( "RFC 9651 s4.2.10: a four-byte UTF-8 sequence %f0%9f%98%80 (U+1F600) is valid"
    , bareOf "%\"%f0%9f%98%80\"" == Just (SFDisplayString "\xf0\x9f\x98\x80") )
  , ( "RFC 9651 s4.2.10: an empty Display String %\"\""
    , bareOf "%\"\"" == Just (SFDisplayString "") )
  , ( "RFC 9651 s4.2.10: a Display String with Parameters"
    , parseItem "%\"a\";x=1" == Just (Item (SFDisplayString "a") [("x", int 1)]) )
  ]

sfLimitTests :: [(String, Bool)]
sfLimitTests =
  [ ( "RFC 9651 s3.1: \"Parsers MUST support Lists containing at least 1024 members\""
    , fmap length (parseList (B.intercalate ", " (replicate 1024 "a"))) == Just 1024 )
  , ( "RFC 9651 s3.1.1: \"Parsers MUST support Inner Lists containing at least 256 members\""
    , parseList ("(" <> B.intercalate " " (replicate 256 "1") <> ")") == Just [InnerList (replicate 256 (Item (int 1) [])) []] )
  , ( "RFC 9651 s3.1.2: \"Parsers MUST support at least 256 parameters on an Item\""
    , fmap length (paramsOf ("1" <> B.concat [";p" <> BC.pack (show i) | i <- [1 .. 256 :: Int]])) == Just 256 )
  , ( "RFC 9651 s3.1.2: \"support parameter keys with at least 64 characters\""
    , paramsOf ("1;" <> BC.replicate 64 'k' <> "=1") == Just [(BC.replicate 64 'k', int 1)] )
  , ( "RFC 9651 s3.2: \"Parsers MUST support Dictionaries containing at least 1024 key/value pairs\""
    , fmap length (parseDictionary (B.intercalate ", " ["k" <> BC.pack (show i) <> "=1" | i <- [1 .. 1024 :: Int]])) == Just 1024 )
  , ( "RFC 9651 s3.2: \"keys with at least 64 characters\""
    , parseDictionary (BC.replicate 64 'k' <> "=1") == Just [(BC.replicate 64 'k', item (int 1))] )
  , ( "RFC 9651 s3.3.3: \"Parsers MUST support Strings (after any decoding) with at least 1024 characters\""
    , bareOf ("\"" <> BC.replicate 1024 'x' <> "\"") == Just (SFString (BC.replicate 1024 'x')) )
  , ( "RFC 9651 s3.3.3: 1024 characters after decoding, each written as an escape"
    , bareOf ("\"" <> BC.replicate 2048 '\\' <> "\"") == Just (SFString (BC.replicate 1024 '\\')) )
  , ( "RFC 9651 s3.3.4: \"Parsers MUST support Tokens with at least 512 characters\""
    , bareOf (BC.replicate 512 't') == Just (tok (BC.replicate 512 't')) )
  , ( "RFC 9651 s3.3.5: \"Parsers MUST support Byte Sequences with at least 16384 octets after decoding\""
    , bareOf (":" <> BC.replicate 21848 'A' <> ":") == Just (SFByteSequence (BC.replicate 16386 '\0')) )
  , ( "RFC 9651 s3.1: a List of 1024 Inner Lists each of 256 members"
    , fmap length (parseList (B.intercalate ", " (replicate 1024 ("(" <> B.intercalate " " (replicate 256 "a") <> ")")))) == Just 1024 )
  ]

sfSerializeTests :: [(String, Bool)]
sfSerializeTests =
  [ ( "RFC 9651 s4.1 step 1: \"If the structure is a Dictionary or List and its value is empty ... do not serialize the field at all\" -- API: the empty string, meaning the field is not sent"
    , serializeList [] == Just "" )
  , ( "RFC 9651 s4.1 step 1: an empty Dictionary serializes to nothing"
    , serializeDictionary [] == Just "" )
  , ( "RFC 9651 s4.1.1 step 2.3: members are separated by \",\" and \"a single SP\" -- \"a, b\""
    , serializeList [item (tok "a"), item (tok "b")] == Just "a, b" )
  , ( "RFC 9651 s4.1.1: a single member has no separator"
    , serializeList [item (tok "a")] == Just "a" )
  , ( "RFC 9651 s4.1.1.1: an Inner List is \"(\" items separated by a single SP \")\" then its Parameters -- \"(1 2);a=1\""
    , serializeList [InnerList [Item (int 1) [], Item (int 2) []] [("a", int 1)]] == Just "(1 2);a=1" )
  , ( "RFC 9651 s4.1.1.1: an empty Inner List is \"()\""
    , serializeList [InnerList [] []] == Just "()" )
  , ( "RFC 9651 s4.1.1.1: Parameters on an inner Item -- \"(1;x 2)\""
    , serializeList [InnerList [Item (int 1) [("x", SFBoolean True)], Item (int 2) []] []] == Just "(1;x 2)" )
  , ( "RFC 9651 s4.1.1.2 step 2.3: \"If param_value is not Boolean true: Append = ... \" -- true is omitted: \"1;a\""
    , serializeItem (Item (int 1) [("a", SFBoolean True)]) == Just "1;a" )
  , ( "RFC 9651 s4.1.1.2: Boolean false is written -- \"1;a=?0\""
    , serializeItem (Item (int 1) [("a", SFBoolean False)]) == Just "1;a=?0" )
  , ( "RFC 9651 s4.1.1.2: parameters in order, each preceded by \";\" with no SP -- \"1;a=1;b=2\""
    , serializeItem (Item (int 1) [("a", int 1), ("b", int 2)]) == Just "1;a=1;b=2" )
  , ( "RFC 9651 s4.1.1.3 step 2: \"If input_key contains characters not in lcalpha, DIGIT, _, -, ., or *, fail serialization\" -- an uppercase key fails"
    , isNothing (serializeItem (Item (int 1) [("A", int 1)])) )
  , ( "RFC 9651 s4.1.1.3 step 3: \"If the first character of input_key is not lcalpha or *, fail serialization\" -- \"1a\""
    , isNothing (serializeItem (Item (int 1) [("1a", int 1)])) )
  , ( "RFC 9651 s4.1.1.3 step 3: an empty key has no first character: fails"
    , isNothing (serializeItem (Item (int 1) [("", int 1)])) )
  , ( "RFC 9651 s4.1.1.3: a key with SP fails"
    , isNothing (serializeItem (Item (int 1) [("a b", int 1)])) )
  , ( "RFC 9651 s4.1.1.3: a key of \"*\" and one with \"_-.\" serialize"
    , serializeItem (Item (int 1) [("*", int 1), ("a_b-c.d", int 2)]) == Just "1;*=1;a_b-c.d=2" )
  , ( "RFC 9651 s4.1.2 step 2.2: \"If member_value is Boolean true: Append ... Serializing Parameters\" (no \"=\") -- \"a=?0, b\""
    , serializeDictionary [("a", item (SFBoolean False)), ("b", item (SFBoolean True))] == Just "a=?0, b" )
  , ( "RFC 9651 s4.1.2: a true member with Parameters -- \"b;x=1\""
    , serializeDictionary [("b", itemP (SFBoolean True) [("x", int 1)])] == Just "b;x=1" )
  , ( "RFC 9651 s4.1.2 step 2.3.2: an Inner List member -- \"a=(1 2)\""
    , serializeDictionary [("a", InnerList [Item (int 1) [], Item (int 2) []] [])] == Just "a=(1 2)" )
  , ( "RFC 9651 s4.1.2 step 2.4: members separated by \", \""
    , serializeDictionary [("a", item (int 1)), ("b", item (int 2))] == Just "a=1, b=2" )
  , ( "RFC 9651 s4.1.2: an invalid Dictionary key fails serialization"
    , isNothing (serializeDictionary [("A", item (int 1))]) )
  , ( "RFC 9651 s4.1.2: an Inner List whose value is an empty list with a true... (member value Inner List, not Boolean) -- \"a=()\""
    , serializeDictionary [("a", InnerList [] [])] == Just "a=()" )
  -- integers and decimals
  , ( "RFC 9651 s4.1.4: 0 is \"0\""
    , serializeItem (Item (int 0) []) == Just "0" )
  , ( "RFC 9651 s4.1.4 step 3: \"If input_integer is less than ... 0, append -\" -- -5"
    , serializeItem (Item (int (-5)) []) == Just "-5" )
  , ( "RFC 9651 s4.1.4 step 1: 999999999999999 is in range"
    , serializeItem (Item (int 999999999999999) []) == Just "999999999999999" )
  , ( "RFC 9651 s4.1.4 step 1: \"If input_integer is not an integer in the range of -999,999,999,999,999 to 999,999,999,999,999 inclusive, fail serialization\" -- 10^15"
    , isNothing (serializeItem (Item (int 1000000000000000) [])) )
  , ( "RFC 9651 s4.1.4 step 1: -10^15 fails"
    , isNothing (serializeItem (Item (int (-1000000000000000)) [])) )
  , ( "RFC 9651 s4.1.5: 1.5 is \"1.5\""
    , serializeItem (Item (dec (3 % 2)) []) == Just "1.5" )
  , ( "RFC 9651 s4.1.5 step 8: \"If input_decimal's fractional component is zero, append 0\" -- 1 is \"1.0\""
    , serializeItem (Item (dec 1) []) == Just "1.0" )
  , ( "RFC 9651 s4.1.5 step 6: \"if it is zero, append 0\" -- 0.5 is \"0.5\""
    , serializeItem (Item (dec (1 % 2)) []) == Just "0.5" )
  , ( "RFC 9651 s4.1.5 step 5: -1.5 is \"-1.5\""
    , serializeItem (Item (dec (-3 % 2)) []) == Just "-1.5" )
  , ( "RFC 9651 s4.1.5 step 9: \"the significant digits of input_decimal's fractional component\" -- 1.25 is \"1.25\", not \"1.250\""
    , serializeItem (Item (dec (5 % 4)) []) == Just "1.25" )
  , ( "RFC 9651 s4.1.5 step 2: \"round it to three decimal places, rounding the final digit to the nearest value\" -- 1.0004 is \"1.0\""
    , serializeItem (Item (dec (10004 % 10000)) []) == Just "1.0" )
  , ( "RFC 9651 s4.1.5 step 2: 1.0006 rounds to \"1.001\""
    , serializeItem (Item (dec (10006 % 10000)) []) == Just "1.001" )
  , ( "RFC 9651 s4.1.5 step 2: \"or to the even value if it is equidistant\" -- 1.0005 rounds to 1.000, written \"1.0\""
    , serializeItem (Item (dec (10005 % 10000)) []) == Just "1.0" )
  , ( "RFC 9651 s4.1.5 step 2: equidistant 1.0015 rounds to the even 1.002"
    , serializeItem (Item (dec (10015 % 10000)) []) == Just "1.002" )
  , ( "RFC 9651 s4.1.5 step 2: equidistant 0.0025 rounds to the even 0.002"
    , serializeItem (Item (dec (25 % 10000)) []) == Just "0.002" )
  , ( "RFC 9651 s4.1.5 step 3: 12 integer digits are allowed -- 999999999999.999"
    , serializeItem (Item (dec (999999999999999 % 1000)) []) == Just "999999999999.999" )
  , ( "RFC 9651 s4.1.5 step 3: \"If input_decimal has more than 12 significant digits to the left of the decimal point after rounding, fail serialization\" -- 10^12"
    , isNothing (serializeItem (Item (dec 1000000000000) [])) )
  , ( "RFC 9651 s4.1.5 step 3: \"after rounding\" -- 999999999999.9995 rounds up to 13 digits and fails"
    , isNothing (serializeItem (Item (dec (9999999999999995 % 10000)) [])) )
  , ( "RFC 9651 s4.1.5: 0 as a Decimal is \"0.0\""
    , serializeItem (Item (dec 0) []) == Just "0.0" )
  , ( "RFC 9651 s4.1.5: a Decimal of 1/3 rounds to \"0.333\""
    , serializeItem (Item (dec (1 % 3)) []) == Just "0.333" )
  , ( "RFC 9651 s4.1.5: a Decimal of 2/3 rounds to \"0.667\""
    , serializeItem (Item (dec (2 % 3)) []) == Just "0.667" )
  -- strings
  , ( "RFC 9651 s4.1.6: \"abc\" is DQUOTE abc DQUOTE"
    , serializeItem (Item (SFString "abc") []) == Just "\"abc\"" )
  , ( "RFC 9651 s4.1.6 step 4.1: \"If char is \\ or DQUOTE: Append \\\" -- both are escaped"
    , serializeItem (Item (SFString "a\"b\\c") []) == Just "\"a\\\"b\\\\c\"" )
  , ( "RFC 9651 s4.1.6: the empty String"
    , serializeItem (Item (SFString "") []) == Just "\"\"" )
  , ( "RFC 9651 s4.1.6 step 2: \"If input_string contains characters in the range %x00-1f or %x7f-ff ... fail serialization\" -- HTAB"
    , isNothing (serializeItem (Item (SFString "a\tb") [])) )
  , ( "RFC 9651 s4.1.6 step 2: DEL fails"
    , isNothing (serializeItem (Item (SFString "a\x7f") [])) )
  , ( "RFC 9651 s4.1.6 step 2: a non-ASCII octet fails"
    , isNothing (serializeItem (Item (SFString "\xc3\xbc") [])) )
  , ( "RFC 9651 s4.1.6: SP is allowed"
    , serializeItem (Item (SFString "a b") []) == Just "\"a b\"" )
  -- tokens
  , ( "RFC 9651 s4.1.7: \"abc\""
    , serializeItem (Item (tok "abc") []) == Just "abc" )
  , ( "RFC 9651 s4.1.7: \"*\""
    , serializeItem (Item (tok "*") []) == Just "*" )
  , ( "RFC 9651 s4.1.7: \"a:b/c\""
    , serializeItem (Item (tok "a:b/c") []) == Just "a:b/c" )
  , ( "RFC 9651 s4.1.7 step 2: \"If the first character of input_token is not ALPHA or *, ... fail\" -- \"1a\""
    , isNothing (serializeItem (Item (tok "1a") [])) )
  , ( "RFC 9651 s4.1.7 step 2: an empty Token has no first character: fails"
    , isNothing (serializeItem (Item (tok "") [])) )
  , ( "RFC 9651 s4.1.7 step 2: \"the remaining portion contains a character not in tchar, :, or /\" -- SP fails"
    , isNothing (serializeItem (Item (tok "a b") [])) )
  , ( "RFC 9651 s4.1.7: a comma fails"
    , isNothing (serializeItem (Item (tok "a,b") [])) )
  , ( "RFC 9651 s4.1.7: an uppercase first letter is ALPHA and serializes"
    , serializeItem (Item (tok "Abc") []) == Just "Abc" )
  , ( "RFC 9651 s4.1.7: a DQUOTE in a Token fails"
    , isNothing (serializeItem (Item (tok "a\"b") [])) )
  -- byte sequences
  , ( "RFC 9651 s4.1.8: \"hello\" is \":aGVsbG8=:\" (\"required to be padded with =\")"
    , serializeItem (Item (SFByteSequence "hello") []) == Just ":aGVsbG8=:" )
  , ( "RFC 9651 s4.1.8: the empty Byte Sequence is \"::\""
    , serializeItem (Item (SFByteSequence "") []) == Just "::" )
  , ( "RFC 9651 s4.1.8: one byte is padded with \"==\""
    , serializeItem (Item (SFByteSequence "\x01") []) == Just ":AQ==:" )
  , ( "RFC 9651 s4.1.8: \"encoded data SHOULD have pad bits set to zero\" -- 0xff is \":/w==:\""
    , serializeItem (Item (SFByteSequence "\xff") []) == Just ":/w==:" )
  -- booleans, dates
  , ( "RFC 9651 s4.1.9: true is \"?1\""
    , serializeItem (Item (SFBoolean True) []) == Just "?1" )
  , ( "RFC 9651 s4.1.9: false is \"?0\""
    , serializeItem (Item (SFBoolean False) []) == Just "?0" )
  , ( "RFC 9651 s4.1.10: a Date is \"@\" then the Integer"
    , serializeItem (Item (SFDate 1659578233) []) == Just "@1659578233" )
  , ( "RFC 9651 s4.1.10: a negative Date"
    , serializeItem (Item (SFDate (-1)) []) == Just "@-1" )
  , ( "RFC 9651 s4.1.10 / s4.1.4: a Date outside the Integer range fails"
    , isNothing (serializeItem (Item (SFDate 1000000000000000) [])) )
  -- display strings
  , ( "RFC 9651 s4.1.11: ASCII is written as is between %\" and \""
    , serializeItem (Item (SFDisplayString "abc") []) == Just "%\"abc\"" )
  , ( "RFC 9651 s4.1.11 step 4.1: non-ASCII bytes are percent-encoded in lowercase hex"
    , serializeItem (Item (SFDisplayString "\xc3\xbc") []) == Just "%\"%c3%bc\"" )
  , ( "RFC 9651 s4.1.11 step 4.1: \"%\" is encoded as %25"
    , serializeItem (Item (SFDisplayString "100%") []) == Just "%\"100%25\"" )
  , ( "RFC 9651 s4.1.11 step 4.1: DQUOTE is encoded as %22"
    , serializeItem (Item (SFDisplayString "a\"b") []) == Just "%\"a%22b\"" )
  , ( "RFC 9651 s4.1.11: a backslash is not special in a Display String"
    , serializeItem (Item (SFDisplayString "a\\b") []) == Just "%\"a\\b\"" )
  , ( "RFC 9651 s4.1.11 step 4.1: a control character (HTAB) is encoded as %09"
    , serializeItem (Item (SFDisplayString "a\tb") []) == Just "%\"a%09b\"" )
  , ( "RFC 9651 s4.1.11 step 4.1: DEL is encoded as %7f"
    , serializeItem (Item (SFDisplayString "\x7f") []) == Just "%\"%7f\"" )
  , ( "RFC 9651 s4.1.11 step 2: \"If encoding fails, fail serialization\" -- invalid UTF-8 input (a lone 0x80) fails"
    , isNothing (serializeItem (Item (SFDisplayString "\x80") [])) )
  , ( "RFC 9651 s4.1.11 note: \"[UTF8] prohibits the encoding of ... surrogates; if they occur ..., serialization will fail\""
    , isNothing (serializeItem (Item (SFDisplayString "\xed\xa0\x80") [])) )
  , ( "RFC 9651 s4.1.11: the empty Display String"
    , serializeItem (Item (SFDisplayString "") []) == Just "%\"\"" )
  -- round trips of the RFC's examples
  , ( "RFC 9651 s3.1.2 example round-trips: \"abc;a=1;b=2; cde_456, (ghi;jk=4 l);q=\"9\";r=w\" reserializes canonically"
    , (serializeList =<< parseList "abc;a=1;b=2; cde_456, (ghi;jk=4 l);q=\"9\";r=w") == Just "abc;a=1;b=2;cde_456, (ghi;jk=4 l);q=\"9\";r=w" )
  , ( "RFC 9651 s3.2 example round-trips: \"a=?0, b, c; foo=bar\" reserializes as \"a=?0, b, c;foo=bar\""
    , (serializeDictionary =<< parseDictionary "a=?0, b, c; foo=bar") == Just "a=?0, b, c;foo=bar" )
  , ( "RFC 9651 s4.1.1: a List member that fails (bad parameter key) fails the whole List"
    , isNothing (serializeList [item (int 1), itemP (int 2) [("Bad", int 1)]]) )
  ]

------------------------------------------------------------------------
-- 3. Priority (RFC 9218)

pp :: Maybe Int -> Maybe Bool -> PriorityParams
pp u i = PriorityParams { paramUrgency = u, paramIncremental = i }

prio :: Int -> Bool -> Priority
prio u i = fromMaybe (error "mkPriority") (mkPriority u i)

priorityTests :: [(String, Bool)]
priorityTests =
  [ ( "RFC 9218 s4.1: \"The default is 3\" -- defaultPriority has urgency 3"
    , priorityUrgency defaultPriority == 3 )
  , ( "RFC 9218 s4.2: \"The default value of the incremental parameter is false\""
    , not (priorityIncremental defaultPriority) )
  , ( "RFC 9218 s4.1: \"between 0 and 7 inclusive\" -- mkPriority 0 and 7 succeed"
    , isJust (mkPriority 0 False) && isJust (mkPriority 7 True) )
  , ( "RFC 9218 s4.1: urgency 8 is out of range -- mkPriority fails"
    , isNothing (mkPriority 8 False) )
  , ( "RFC 9218 s4.1: urgency -1 is out of range -- mkPriority fails"
    , isNothing (mkPriority (-1) False) )
  , ( "RFC 9218 s4.1: priorityUrgency returns what was given"
    , priorityUrgency (prio 5 True) == 5 && priorityIncremental (prio 5 True) )
  , ( "RFC 9218 s4: defaultPriority is mkPriority 3 False"
    , mkPriority 3 False == Just defaultPriority )
  -- parsing
  , ( "RFC 9218 s4.1 example: \"priority = u=0\""
    , parsePriorityParams ["u=0"] == Just (pp (Just 0) Nothing) )
  , ( "RFC 9218 s4.2 example: \"priority = u=5, i\""
    , parsePriorityParams ["u=5, i"] == Just (pp (Just 5) (Just True)) )
  , ( "RFC 9218 s4.2: \"i=?0\" is incremental false"
    , parsePriorityParams ["i=?0"] == Just (pp Nothing (Just False)) )
  , ( "RFC 9218 s4.2: \"i=?1\" is incremental true"
    , parsePriorityParams ["i=?1"] == Just (pp Nothing (Just True)) )
  , ( "RFC 9218 s4.1: \"u=7\" is the lowest urgency"
    , parsePriorityParams ["u=7"] == Just (pp (Just 7) Nothing) )
  , ( "RFC 9218 s4: an absent field names no parameters"
    , parsePriorityParams [] == Just noParams )
  , ( "RFC 9218 s4: noParams names nothing"
    , noParams == pp Nothing Nothing )
  , ( "RFC 9651 s3.2: an empty Dictionary -- an empty field value names no parameters"
    , parsePriorityParams [""] == Just noParams )
  , ( "RFC 9218 s4: \"priority parameters with out-of-range values ... MUST be ignored\" -- u=8"
    , parsePriorityParams ["u=8"] == Just noParams )
  , ( "RFC 9218 s4: out-of-range u=-1 is ignored"
    , parsePriorityParams ["u=-1"] == Just noParams )
  , ( "RFC 9218 s4: out-of-range u=100 is ignored"
    , parsePriorityParams ["u=100"] == Just noParams )
  , ( "RFC 9218 s4: \"values of unexpected types MUST be ignored\" -- a Decimal urgency u=3.0"
    , parsePriorityParams ["u=3.0"] == Just noParams )
  , ( "RFC 9218 s4: a String urgency u=\"3\" is ignored"
    , parsePriorityParams ["u=\"3\""] == Just noParams )
  , ( "RFC 9218 s4: a Boolean urgency (bare \"u\") is ignored"
    , parsePriorityParams ["u"] == Just noParams )
  , ( "RFC 9218 s4: a Token urgency u=low is ignored"
    , parsePriorityParams ["u=low"] == Just noParams )
  , ( "RFC 9218 s4: an Integer incremental i=1 is of unexpected type: ignored"
    , parsePriorityParams ["i=1"] == Just noParams )
  , ( "RFC 9218 s4: an Inner List u=(1 2) is ignored"
    , parsePriorityParams ["u=(1 2)"] == Just noParams )
  , ( "RFC 9218 s4: \"unknown priority parameters ... MUST be ignored\" -- x=1"
    , parsePriorityParams ["x=1"] == Just noParams )
  , ( "RFC 9218 s4: an unknown parameter beside known ones does not disturb them"
    , parsePriorityParams ["x=1, u=2, foo, i"] == Just (pp (Just 2) (Just True)) )
  , ( "RFC 9218 s4: an out-of-range urgency does not disturb a valid incremental"
    , parsePriorityParams ["u=9, i"] == Just (pp Nothing (Just True)) )
  , ( "RFC 9651 s3.2: Dictionary member parameters are allowed and irrelevant -- u=1;x=2"
    , parsePriorityParams ["u=1;x=2"] == Just (pp (Just 1) Nothing) )
  , ( "RFC 9651 s4.2.2: \"all but the last instance are ignored\" -- u=1, u=7 is urgency 7"
    , parsePriorityParams ["u=1, u=7"] == Just (pp (Just 7) Nothing) )
  , ( "RFC 9651 s4.2: field lines are combined -- lines \"u=1\" and \"u=2\" give urgency 2"
    , parsePriorityParams ["u=1", "u=2"] == Just (pp (Just 2) Nothing) )
  , ( "RFC 9651 s4.2: lines \"u=1\" and \"i\" combine to both parameters"
    , parsePriorityParams ["u=1", "i"] == Just (pp (Just 1) (Just True)) )
  , ( "RFC 9651 s4.2.2: a later out-of-range value overwrites the key and is then ignored -- u=1, u=9 names no urgency"
    , parsePriorityParams ["u=1, u=9"] == Just noParams )
  , ( "RFC 9651 s4.2: \"If parsing fails, ... the entire field value MUST be ignored\" -- a trailing comma makes the whole field fail"
    , isNothing (parsePriorityParams ["u=1, "]) )
  , ( "RFC 9651 s4.2.3.3: an uppercase key U=1 fails the Dictionary"
    , isNothing (parsePriorityParams ["U=1"]) )
  , ( "RFC 9651 s4.2.2: \"=1\" fails"
    , isNothing (parsePriorityParams ["=1"]) )
  , ( "RFC 9651 s4.2.2: \"u=\" fails"
    , isNothing (parsePriorityParams ["u="]) )
  , ( "RFC 9651 s4.2: a failure in one combined line fails the whole field -- \"u=1\" and \"u=\""
    , isNothing (parsePriorityParams ["u=1", "u="]) )
  , ( "RFC 9651 s4.2: a List-looking value \"(u=1)\" is not a Dictionary: fails"
    , isNothing (parsePriorityParams ["(u=1)"]) )
  , ( "RFC 9651 s4.2 step 2: leading SP is allowed"
    , parsePriorityParams [" u=1"] == Just (pp (Just 1) Nothing) )
  -- applying
  , ( "RFC 9218 s4: \"When receiving an HTTP request that does not carry these priority parameters, a server SHOULD act as if their default values were specified\" -- noParams over the default is the default"
    , applyParams noParams defaultPriority == defaultPriority )
  , ( "RFC 9218 s4.1: u=0 over the default gives urgency 0, incremental false"
    , applyParams (pp (Just 0) Nothing) defaultPriority == prio 0 False )
  , ( "RFC 9218 s4.2: i over the default gives urgency 3, incremental true"
    , applyParams (pp Nothing (Just True)) defaultPriority == prio 3 True )
  , ( "RFC 9218 s4: u=5, i over the default"
    , applyParams (pp (Just 5) (Just True)) defaultPriority == prio 5 True )
  , ( "RFC 9218 s7: \"A PRIORITY_UPDATE frame communicates a complete set of all priority parameters ... Omitting a priority parameter is a signal to use its default value\" -- applying u=1 over the default (not the old value) gives (1, false)"
    , applyParams (pp (Just 1) Nothing) defaultPriority == prio 1 False )
  , ( "RFC 9218 s8: \"The absence of a priority parameter in an HTTP response indicates the server's disinterest in changing the client-provided value\" -- u=1 over the client's (5, true) gives (1, true)"
    , applyParams (pp (Just 1) Nothing) (prio 5 True) == prio 1 True )
  , ( "RFC 9218 s8: a response naming only i=?0 keeps the client's urgency"
    , applyParams (pp Nothing (Just False)) (prio 5 True) == prio 5 False )
  , ( "RFC 9218 s8: a response naming nothing keeps the client's priority"
    , applyParams noParams (prio 6 True) == prio 6 True )
  , ( "RFC 9218 s4: an out-of-range urgency given directly to applyParams is ignored (API: \"so is the urgency if one named is out of range\")"
    , applyParams (pp (Just 8) Nothing) (prio 5 True) == prio 5 True )
  , ( "RFC 9218 s4: an out-of-range urgency is ignored but the incremental beside it is applied"
    , applyParams (pp (Just (-1)) (Just False)) (prio 5 True) == prio 5 False )
  , ( "RFC 9651 s4.2 / RFC 9218 s4: a Priority field that fails to parse is treated as absent, so the request gets the defaults"
    , applyParams (fromMaybe noParams (parsePriorityParams ["u=1, "])) defaultPriority == defaultPriority )
  , ( "RFC 9218 s4.1 and s4.2 combined: the parsed example \"u=5, i\" applied to the default is (5, true)"
    , fmap (`applyParams` defaultPriority) (parsePriorityParams ["u=5, i"]) == Just (prio 5 True) )
  , ( "RFC 9218 s8 example: client \"u=5, i\", server \"u=1\" -- the merged priority is (1, true)"
    , (applyParams <$> parsePriorityParams ["u=1"] <*> fmap (`applyParams` defaultPriority) (parsePriorityParams ["u=5, i"])) == Just (prio 1 True) )
  ]

------------------------------------------------------------------------
-- 4. Target

targetTests :: [(String, Bool)]
targetTests =
  [ ( "RFC 9110 s7.1: \"For CONNECT, the request target is the host name and port number of the tunnel destination\" -- connectTarget with a port"
    , connectTarget (Authority (hostOf "example.com") (Just 443)) == Just (TargetConnect (hostOf "example.com") 443) )
  , ( "RFC 9110 s9.3.6: \"There is no default port; a client MUST send the port number\" -- without a port there is no CONNECT target"
    , isNothing (connectTarget (Authority (hostOf "example.com") Nothing)) )
  , ( "RFC 9110 s9.3.6: \"A server MUST reject a CONNECT request that targets an empty or invalid port number\" -- POLICY (API): port 0 gives no target"
    , isNothing (connectTarget (Authority (hostOf "example.com") (Just 0))) )
  , ( "RFC 9112 s3.2.3: \"authority-form = uri-host : port\" -- an IPv6 host with a port"
    , connectTarget (Authority (HostIPv6 (IPv6 0 1)) (Just 8443)) == Just (TargetConnect (HostIPv6 (IPv6 0 1)) 8443) )
  , ( "RFC 9112 s3.2.3: port 65535 is a valid port"
    , connectTarget (Authority (HostIPv4 0x7f000001) (Just (65535 :: Word16))) == Just (TargetConnect (HostIPv4 0x7f000001) 65535) )
  , ( "RFC 9110 s9.3.6: port 1 is valid"
    , connectTarget (Authority (hostOf "example.com") (Just 1)) == Just (TargetConnect (hostOf "example.com") 1) )
  -- validForMethod
  , ( "RFC 9110 s7.1: the CONNECT form is valid for CONNECT"
    , validForMethod CONNECT (TargetConnect (hostOf "example.com") 443) )
  , ( "RFC 9110 s7.1: \"These forms MUST NOT be used with other methods\" -- the CONNECT form with GET"
    , not (validForMethod GET (TargetConnect (hostOf "example.com") 443)) )
  , ( "RFC 9110 s7.1: the CONNECT form with OPTIONS is invalid"
    , not (validForMethod OPTIONS (TargetConnect (hostOf "example.com") 443)) )
  , ( "RFC 9110 s7.1: the CONNECT form with POST is invalid"
    , not (validForMethod POST (TargetConnect (hostOf "example.com") 443)) )
  , ( "RFC 9110 s9.3.7: \"An OPTIONS request with an asterisk (*) as the request target\" -- the asterisk form is valid for OPTIONS"
    , validForMethod OPTIONS TargetAsterisk )
  , ( "RFC 9110 s7.1: the asterisk form with GET is invalid"
    , not (validForMethod GET TargetAsterisk) )
  , ( "RFC 9110 s7.1: the asterisk form with HEAD is invalid"
    , not (validForMethod HEAD TargetAsterisk) )
  , ( "RFC 9110 s7.1: the asterisk form with CONNECT is invalid"
    , not (validForMethod CONNECT TargetAsterisk) )
  , ( "RFC 9110 s7.1: the asterisk form with an extension method is invalid"
    , not (validForMethod (fromMaybe (error "mkMethod") (mkMethod "PURGE")) TargetAsterisk) )
  , ( "RFC 9110 s7.1: an ordinary target URI is valid for GET"
    , validForMethod GET (uri "example.com" "/" Nothing) )
  , ( "RFC 9110 s9.3.7: \"If the request target is not an asterisk, the OPTIONS request applies to ... the target resource\" -- an ordinary target is valid for OPTIONS"
    , validForMethod OPTIONS (uri "example.com" "/" Nothing) )
  , ( "RFC 8441 s4 / RFC 9220 (API: \"an extended CONNECT ... has an ordinary target URI\") -- an ordinary target is valid for CONNECT"
    , validForMethod CONNECT (uri "example.com" "/chat" Nothing) )
  , ( "RFC 9110 s7.1: an ordinary target is valid for an extension method"
    , validForMethod (fromMaybe (error "mkMethod") (mkMethod "PURGE")) (uri "example.com" "/" Nothing) )
  , ( "RFC 9110 s7.1: an ordinary target is valid for TRACE, PUT, DELETE, PATCH"
    , all (`validForMethod` uri "example.com" "/" Nothing) [TRACE, PUT, DELETE, PATCH] )
  -- normalizeEmptyPath
  , ( "RFC 9110 s4.2.3: \"When not being used as the target of an OPTIONS request, an empty path component is equivalent to an absolute path of /, so the normal form is to provide a path of /\" -- GET"
    , normalizeEmptyPath GET (TargetURI HTTPS (auth "example.com") (mkPath' "") Nothing) == uri "example.com" "/" Nothing )
  , ( "RFC 9110 s4.2.3: \"When not being used as the target of an OPTIONS request\" -- for OPTIONS the empty path is kept"
    , normalizeEmptyPath OPTIONS (TargetURI HTTPS (auth "example.com") (mkPath' "") Nothing) == TargetURI HTTPS (auth "example.com") (mkPath' "") Nothing )
  , ( "RFC 9110 s4.2.3: the query is kept when the empty path is normalized"
    , normalizeEmptyPath GET (TargetURI HTTPS (auth "example.com") (mkPath' "") (Just (mkQuery' "q"))) == uri "example.com" "/" (Just "q") )
  , ( "RFC 9110 s4.2.3: a non-empty path is unchanged"
    , normalizeEmptyPath GET (uri "example.com" "/x" Nothing) == uri "example.com" "/x" Nothing )
  , ( "RFC 9110 s4.2.3: the asterisk target is unchanged"
    , normalizeEmptyPath GET TargetAsterisk == TargetAsterisk )
  , ( "RFC 9110 s4.2.3: a CONNECT target is unchanged"
    , normalizeEmptyPath CONNECT (TargetConnect (hostOf "example.com") 443) == TargetConnect (hostOf "example.com") 443 )
  , ( "RFC 9110 s4.2.3 (API: \"a default port is kept\") -- POLICY: normalizeEmptyPath does not remove a default port"
    , normalizeEmptyPath GET (TargetURI HTTPS (auth "example.com:443") (mkPath' "") Nothing) == TargetURI HTTPS (auth "example.com:443") (mkPath' "/") Nothing )
  , ( "RFC 9110 s4.2.3 (API: \"percent-encodings in the path and query are kept\") -- POLICY: /%7Ea is not decoded"
    , normalizeEmptyPath GET (uri "example.com" "/%7Ea" Nothing) == uri "example.com" "/%7Ea" Nothing )
  , ( "RFC 9110 s4.2.3: normalization applies for HEAD and POST and extension methods, not only GET"
    , all (\m -> normalizeEmptyPath m (TargetURI HTTPS (auth "example.com") (mkPath' "") Nothing) == uri "example.com" "/" Nothing) [HEAD, POST, PUT, fromMaybe (error "mkMethod") (mkMethod "PURGE")] )
  , ( "RFC 9110 s4.2.3: normalizeEmptyPath is idempotent"
    , let t = normalizeEmptyPath GET (TargetURI HTTPS (auth "example.com") (mkPath' "") Nothing) in normalizeEmptyPath GET t == t )
  -- TargetContext
  , ( "RFC 9112 s3.3: the context's scheme and default authority are what reconstruct a target"
    , contextScheme ctx == HTTPS && isNothing (contextDefaultAuthority ctx) )
  ]

------------------------------------------------------------------------
-- Host-name syntax (RFC 952, RFC 1123 s2.1, RFC 1034 s3.5, RFC 3986 s3.2.2)

hostNameTests :: [(String, Bool)]
hostNameTests =
  [ ( "RFC 952: \"a text string ... drawn from the alphabet (A-Z), digits (0-9), minus sign (-), and period (.)\" -- example.com is a DNS host name"
    , isDnsHostName (regName "example.com") )
  , ( "RFC 1123 s2.1: \"the restriction on the first character is relaxed to allow either a letter or a digit\" -- 1a.example is a host name"
    , isDnsHostName (regName "1a.example") )
  , ( "RFC 952: \"The last character must not be a minus sign\" -- a-.example is not a host name"
    , not (isDnsHostName (regName "a-.example")) )
  , ( "RFC 952: a label may not start with a minus sign -- -a.example"
    , not (isDnsHostName (regName "-a.example")) )
  , ( "RFC 952: a hyphen inside a label is allowed -- a-b.example"
    , isDnsHostName (regName "a-b.example") )
  , ( "RFC 952 / RFC 1034: an empty label (a..b) is not a host name"
    , not (isDnsHostName (regName "a..b")) )
  , ( "RFC 3986 s3.2.2: \"The rightmost domain label ... may be followed by a single .\" -- example.com. is a host name"
    , isDnsHostName (regName "example.com.") )
  , ( "RFC 3986 s3.2.2: only a single trailing dot -- example.com.. is not a host name"
    , not (isDnsHostName (regName "example.com..")) )
  , ( "RFC 1034 s3.5: \"labels must be 63 characters or less\" -- a 63-character label"
    , isDnsHostName (regName (BC.replicate 63 'a' <> ".example")) )
  , ( "RFC 1034 s3.5: a 64-character label is not a host name"
    , not (isDnsHostName (regName (BC.replicate 64 'a' <> ".example"))) )
  , ( "RFC 1123 s2.1: \"SHOULD handle host names of up to 255 characters\"; API: at most 253 -- a 253-character name"
    , isDnsHostName (regName (B.intercalate "." (replicate 4 (BC.replicate 62 'a')) <> ".a")) )
  , ( "RFC 1034 s3.1: names are limited to 255 octets, which is 253 text characters; a 254-character name is not a host name"
    , not (isDnsHostName (regName (B.intercalate "." (replicate 4 (BC.replicate 62 'a')) <> ".ab"))) )
  , ( "RFC 952: an underscore is not in the host name alphabet -- my_service is not a DNS host name"
    , not (isDnsHostName (regName "my_service")) )
  , ( "API (POLICY): isHostNameOrUnderscored allows underscores where a letter or digit is -- my_service"
    , isHostNameOrUnderscored (regName "my_service") )
  , ( "API (POLICY): _dmarc.example.com is accepted by isHostNameOrUnderscored"
    , isHostNameOrUnderscored (regName "_dmarc.example.com") )
  , ( "API: isHostNameOrUnderscored still rejects a leading hyphen"
    , not (isHostNameOrUnderscored (regName "-a.example")) )
  , ( "API: isHostNameOrUnderscored still rejects percent-encoding"
    , not (isHostNameOrUnderscored (regName "ho%40st")) )
  , ( "RFC 3986 s3.2.2: reg-name allows pct-encoded, but a DNS host name does not -- ho%40st"
    , not (isDnsHostName (regName "ho%40st")) )
  , ( "RFC 3986 s3.2.2: reg-name allows sub-delims, but a DNS host name does not -- exa!mple"
    , not (isDnsHostName (regName "exa!mple")) )
  , ( "RFC 952: \"~\" (unreserved in RFC 3986) is not in the host name alphabet"
    , not (isDnsHostName (regName "exa~mple")) )
  , ( "RFC 1123 s2.1 discussion: \"at least the highest-level component label will be alphabetic\" -- example.123 is not a host name"
    , not (isDnsHostName (regName "example.123")) )
  , ( "RFC 1123 s2.1: a single all-numeric label 2130706433 is not a host name"
    , not (isDnsHostName (regName "2130706433")) )
  , ( "API: internationalized top-level labels such as xn--p1ai contain digits and hyphens and are host names"
    , isDnsHostName (regName "xn--p1ai") )
  , ( "API: a single label (localhost) is a host name"
    , isDnsHostName (regName "localhost") )
  -- numeric look-alikes
  , ( "API: 2130706433 is a numeric look-alike (inet_aton reads it as 127.0.0.1)"
    , isNumericLookalike (regName "2130706433") )
  , ( "API: 127.1 is a numeric look-alike"
    , isNumericLookalike (regName "127.1") )
  , ( "API: 0177.0.0.1 (octal) is a numeric look-alike"
    , isNumericLookalike (regName "0177.0.0.1") )
  , ( "API: 0x7f.0.0.1 (hex) is a numeric look-alike"
    , isNumericLookalike (regName "0x7f.0.0.1") )
  , ( "API: 0x7f000001 is a numeric look-alike"
    , isNumericLookalike (regName "0x7f000001") )
  , ( "API: \"A single trailing dot is ignored\" -- 2130706433. is a look-alike"
    , isNumericLookalike (regName "2130706433.") )
  , ( "API: 256.1.1.1 (not an IPv4address by RFC 3986) is a numeric look-alike"
    , isNumericLookalike (regName "256.1.1.1") )
  , ( "API: 1.2.3 is a numeric look-alike"
    , isNumericLookalike (regName "1.2.3") )
  , ( "RFC 1123 s2.1: example.com is not a look-alike"
    , not (isNumericLookalike (regName "example.com")) )
  , ( "API: what matters is the last label -- 123.example is not a look-alike"
    , not (isNumericLookalike (regName "123.example")) )
  , ( "API: xn--p1ai is not a look-alike"
    , not (isNumericLookalike (regName "xn--p1ai")) )
  , ( "API: example.0x1 is a look-alike (hex last label)"
    , isNumericLookalike (regName "example.0x1") )
  -- hostAllowed
  , ( "API: hostAllowed AnyRegName accepts any registered name"
    , hostAllowed AnyRegName (hostOf "ho%40st") && hostAllowed AnyRegName (hostOf "2130706433") )
  , ( "API: hostAllowed NoNumericLookalikes rejects 2130706433"
    , not (hostAllowed NoNumericLookalikes (hostOf "2130706433")) )
  , ( "API: hostAllowed NoNumericLookalikes accepts ho%40st"
    , hostAllowed NoNumericLookalikes (hostOf "ho%40st") )
  , ( "API: hostAllowed HostNamesOnly rejects ho%40st"
    , not (hostAllowed HostNamesOnly (hostOf "ho%40st")) )
  , ( "API: hostAllowed HostNamesOnly accepts example.com"
    , hostAllowed HostNamesOnly (hostOf "example.com") )
  , ( "API: hostAllowed HostNamesOnly accepts my_service"
    , hostAllowed HostNamesOnly (hostOf "my_service") )
  , ( "API: hostAllowed HostNamesOnly rejects 127.1"
    , not (hostAllowed HostNamesOnly (hostOf "127.1")) )
  , ( "API: \"IP addresses are always accepted\" -- IPv4 under every policy"
    , all (\p -> hostAllowed p (HostIPv4 0x7f000001)) [AnyRegName, NoNumericLookalikes, HostNamesOnly] )
  , ( "API: \"IP addresses are always accepted\" -- IPv6 under every policy"
    , all (\p -> hostAllowed p (HostIPv6 (IPv6 0 1))) [AnyRegName, NoNumericLookalikes, HostNamesOnly] )
  , ( "API: hostAllowed HostNamesOnly accepts a trailing-dot name"
    , hostAllowed HostNamesOnly (hostOf "example.com.") )
  , ( "API: hostAllowed HostNamesOnly rejects an empty label"
    , not (hostAllowed HostNamesOnly (hostOf "a..b")) )
  , ( "RFC 3986 s3.2.2: parseAuthority decodes percent-encoded unreserved characters, so ho%41st is the host name hoast"
    , hostOf "ho%41st" == hostOf "hoast" && hostAllowed HostNamesOnly (hostOf "ho%41st") )
  ]
