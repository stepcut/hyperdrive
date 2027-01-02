{-# LANGUAGE OverloadedStrings #-}
-- | QPACK's static table (RFC 9204, Section 3.1 and Appendix A). The
-- tests compare it with the RFC's text.
module Hyperdrive.QPACK.Static
  ( staticTable
  , staticEntry
  , findField
  , findName
  ) where

import Data.Array (Array, listArray, (!))
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as M

-- | The entries, from index 0.
staticTable :: [(ByteString, ByteString)]
staticTable =
  [ (":authority", "")
  , (":path", "/")
  , ("age", "0")
  , ("content-disposition", "")
  , ("content-length", "0")
  , ("cookie", "")
  , ("date", "")
  , ("etag", "")
  , ("if-modified-since", "")
  , ("if-none-match", "")
  , ("last-modified", "")
  , ("link", "")
  , ("location", "")
  , ("referer", "")
  , ("set-cookie", "")
  , (":method", "CONNECT")
  , (":method", "DELETE")
  , (":method", "GET")
  , (":method", "HEAD")
  , (":method", "OPTIONS")
  , (":method", "POST")
  , (":method", "PUT")
  , (":scheme", "http")
  , (":scheme", "https")
  , (":status", "103")
  , (":status", "200")
  , (":status", "304")
  , (":status", "404")
  , (":status", "503")
  , ("accept", "*/*")
  , ("accept", "application/dns-message")
  , ("accept-encoding", "gzip, deflate, br")
  , ("accept-ranges", "bytes")
  , ("access-control-allow-headers", "cache-control")
  , ("access-control-allow-headers", "content-type")
  , ("access-control-allow-origin", "*")
  , ("cache-control", "max-age=0")
  , ("cache-control", "max-age=2592000")
  , ("cache-control", "max-age=604800")
  , ("cache-control", "no-cache")
  , ("cache-control", "no-store")
  , ("cache-control", "public, max-age=31536000")
  , ("content-encoding", "br")
  , ("content-encoding", "gzip")
  , ("content-type", "application/dns-message")
  , ("content-type", "application/javascript")
  , ("content-type", "application/json")
  , ("content-type", "application/x-www-form-urlencoded")
  , ("content-type", "image/gif")
  , ("content-type", "image/jpeg")
  , ("content-type", "image/png")
  , ("content-type", "text/css")
  , ("content-type", "text/html; charset=utf-8")
  , ("content-type", "text/plain")
  , ("content-type", "text/plain;charset=utf-8")
  , ("range", "bytes=0-")
  , ("strict-transport-security", "max-age=31536000")
  , ("strict-transport-security", "max-age=31536000; includesubdomains")
  , ("strict-transport-security", "max-age=31536000; includesubdomains; preload")
  , ("vary", "accept-encoding")
  , ("vary", "origin")
  , ("x-content-type-options", "nosniff")
  , ("x-xss-protection", "1; mode=block")
  , (":status", "100")
  , (":status", "204")
  , (":status", "206")
  , (":status", "302")
  , (":status", "400")
  , (":status", "403")
  , (":status", "421")
  , (":status", "425")
  , (":status", "500")
  , ("accept-language", "")
  , ("access-control-allow-credentials", "FALSE")
  , ("access-control-allow-credentials", "TRUE")
  , ("access-control-allow-headers", "*")
  , ("access-control-allow-methods", "get")
  , ("access-control-allow-methods", "get, post, options")
  , ("access-control-allow-methods", "options")
  , ("access-control-expose-headers", "content-length")
  , ("access-control-request-headers", "content-type")
  , ("access-control-request-method", "get")
  , ("access-control-request-method", "post")
  , ("alt-svc", "clear")
  , ("authorization", "")
  , ("content-security-policy", "script-src 'none'; object-src 'none'; base-uri 'none'")
  , ("early-data", "1")
  , ("expect-ct", "")
  , ("forwarded", "")
  , ("if-range", "")
  , ("origin", "")
  , ("purpose", "prefetch")
  , ("server", "")
  , ("timing-allow-origin", "*")
  , ("upgrade-insecure-requests", "1")
  , ("user-agent", "")
  , ("x-forwarded-for", "")
  , ("x-frame-options", "deny")
  , ("x-frame-options", "sameorigin")
  ]

tableLength :: Int
tableLength = 99

entries :: Array Int (ByteString, ByteString)
entries = listArray (0, tableLength - 1) staticTable

-- = https://www.rfc-editor.org/rfc/rfc9204#section-3.1
-- # Note that the QPACK static table is indexed from 0, whereas the HPACK
-- # static table is indexed from 1.

-- | The entry at an index.
staticEntry :: Int -> Maybe (ByteString, ByteString)
staticEntry i
  | i >= 0 && i < tableLength = Just (entries ! i)
  | otherwise = Nothing

fields :: M.Map (ByteString, ByteString) Int
fields = M.fromListWith min (zip staticTable [0 ..])

names :: M.Map ByteString Int
names = M.fromListWith min (zip (map fst staticTable) [0 ..])

-- | The entry with this name and value.
findField :: ByteString -> ByteString -> Maybe Int
findField n v = M.lookup (n, v) fields

-- | The first entry with this name: the lowest index is the shortest.
findName :: ByteString -> Maybe Int
findName n = M.lookup n names
