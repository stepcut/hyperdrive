{-# LANGUAGE OverloadedStrings #-}
-- | The fields that neither HPACK's encoder nor QPACK's lets into a
-- table (docs/http2-core-design.md, H2).
module Hyperdrive.HPACK.NeverIndexed (neverIndexedNames) where

import Data.ByteString (ByteString)

-- = https://www.rfc-editor.org/rfc/rfc7541#section-7.1.3
-- # An encoder might also choose not to index values for header fields
-- # that are considered to be highly valuable or sensitive to recovery,
-- # such as the Cookie or Authorization header fields.

-- | The names whose fields are always never-indexed literals (H2).
neverIndexedNames :: [ByteString]
neverIndexedNames = ["set-cookie", "www-authenticate", "proxy-authenticate", "authentication-info"]
