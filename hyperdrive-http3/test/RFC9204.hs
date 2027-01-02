-- | Data read from the text of RFC 9204 itself (test/data/rfc9204.txt),
-- so that the tests compare the code with the published text rather
-- than with a copy typed by hand.
module RFC9204
  ( rfc9204
  , staticTableRows
  , exampleB1
  ) where

import Data.Char (isHexDigit, isSpace)
import Data.List (dropWhileEnd, isInfixOf, isPrefixOf, isSuffixOf)
import Data.Word (Word8)
import Numeric (readHex)

rfc9204 :: IO String
rfc9204 = readFile "test/data/rfc9204.txt"

-- | The rows of Appendix A: index, name, value. "Any line breaks that
-- appear within field names or values are due to formatting": one after
-- a space that the break took the place of is put back after a comma or
-- a semicolon.
staticTableRows :: String -> [(Int, String, String)]
staticTableRows text = foldl add [] (concatMap cells appendixA)
  where
    appendixA = takeWhile (not . ("Table 4: Static Table" `isInfixOf`))
              $ dropWhile (not . ("Appendix A." `isPrefixOf`)) (lines text)
    cells l = case splitOn '|' (trim l) of
      ["", i, n, v, ""] | trim i /= "Index" -> [(trim i, trim n, trim v)]
      _ -> []
    add rows ("", n, v) = case reverse rows of
      ((i, n0, v0) : before) -> reverse ((i, n0 ++ n, join v0 v) : before)
      [] -> rows
    add rows (i, n, v) = rows ++ [(read i, n, v)]
    join v0 v | null v = v0
              | any (`isSuffixOf` v0) [";", ","] = v0 ++ " " ++ v
              | otherwise = v0 ++ v

-- | Appendix B.1: the octets of its field section.
exampleB1 :: String -> [Word8]
exampleB1 text = octets (concatMap hex section)
  where
    section = takeWhile (not . ("B.2." `isPrefixOf`)) $ dropWhile (not . ("B.1." `isPrefixOf`)) (lines text)
    hex l = case splitOn '|' l of
      (d : _ : _) | not (null (trim d)), all (\c -> isHexDigit c || isSpace c) d -> filter isHexDigit d
      _ -> []
    octets (a : b : rest) = sum (map fst (readHex [a, b])) : octets rest
    octets _ = []

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, _ : rest) -> a : splitOn c rest
  (a, []) -> [a]

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
