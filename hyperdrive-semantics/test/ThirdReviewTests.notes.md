# Notes from the third independent review

Written on 2026-12-17 by a reviewer (Fable, run as a separate agent) that
saw only the API (`scripts/extract-api`, now with `Hyperdrive.Priority`)
and the texts of RFC 9110, 9112, 9113, 9114, 9651, 9218, 3986, 5952, 1123
and 952. It could type-check its tests against the compiled library but
not run them. It concentrated on what was added since the second review
(`ReviewTests.notes.md`): `ControlData`, `StructuredField`, `Priority`,
`Target`'s host-name policy, and underscore field names. Tests:
`ThirdReviewTests.hs`; 5 of 695 failed when first run, all C1's.

What was done about each point:

| Point | Outcome |
|---|---|
| C1: whitespace around field values | Decided with the user: kept, stripped for both protocols. The reason was restated (docs/http2-core-design.md, D11; `stripWhitespace`; the duvet exception): for HTTP/2 a deviation on the survey of nine implementations and Envoy's experience, not "as HTTP/1.1"; for HTTP/3 no deviation (RFC 9114 has no such rule, RFC 9110 Section 5.5 asks for the removal), with a survey of eight HTTP/3 implementations, none of which refuses it. The five tests changed to follow D11, each with a comment. |
| C2: "RFC 9114 Section 4.3 repeats it" | Documentation: the module header says 9114 differs (its `:authority` and `Host` rules, `:path` as path-absolute). Whether the mapping meets 9114's additions is open below. |
| C3: framing fields in trailers | Documentation: our policy, as our HTTP/1.1 parser's; the RFCs forbid only sending them. |
| C4: IPvFuture in `HostNames` and `hostAllowed` | Documentation: `hostAllowed` passes it and its callers refuse it; the two now say so. |
| C2's question: 9114's own `:authority`/`Host` and `:path` rules met by the shared mapping? | Open: to investigate. |
| C5 to C7 | Open: to investigate. |
| A1 to A12 | Open: to investigate; the reviewer's tests assert none of these readings. |
| G1 to G6 | Open: to investigate. |

The reviewer's notes follow, as written.

---

## Review notes: hyperdrive-semantics (ControlData, StructuredField, Priority, Target, host names)

Sources: `API.md` and the RFCs in this directory only. `ReviewTests.hs`
holds 695 cases (49 marked POLICY). Tests were not run; expectations come
from the RFC text quoted in each description.

## Conflicts

### C1. Whitespace around regular field values (ControlData.stripWhitespace)

API: "Whitespace around a regular field's value is removed, as HTTP/1.1
removes it, rather than making the message malformed as RFC 9113 Section
8.2.1 says".

RFC 9113 s8.2.1: "A field value MUST NOT start or end with an ASCII
whitespace character (ASCII SP or HTAB, 0x20 or 0x09). ... A request or
response that contains a field that violates any of these conditions MUST
be treated as malformed (Section 8.1.1)."

The deviation is documented and deliberate, but it is a MUST, and the
rationale given (HTTP/1.1 strips OWS) does not transfer: RFC 9110 s5.5
says "When a specific version of HTTP allows such whitespace to appear in
a message, a field parsing implementation MUST exclude such whitespace",
and HTTP/2 is a version that does not allow it. Note that RFC 9114 (HTTP/3)
does *not* repeat the 9113 list of minimal checks; it says only "invalid
characters in field names or values" make a message malformed, so for
HTTP/3 stripping is arguably permitted. The shared module applies one
behaviour to both. Tests (expected: malformed) for a regular field with
leading SP, trailing SP, leading HTAB, an all-whitespace value, and a
trailer value with leading SP will fail against this library.

### C2. "RFC 9114, Section 4.3, which repeats it"

API module header: "control data in pseudo-header fields (RFC 9113,
Section 8.3; RFC 9114, Section 4.3, which repeats it)".

RFC 9114 s4.3.1 adds rules RFC 9113 does not have: "the request MUST
contain either an :authority pseudo-header field or a Host header field.
If these fields are present, they MUST NOT be empty. If both fields are
present, they MUST contain the same value", and its `:path` is defined
with "path-absolute" (no leading "//") where RFC 9113 uses
"absolute-path" (which allows "//"). It also lacks 9113's minimal field
validation list (C1). "Repeats it" claims more sameness than exists.

### C3. Trailers: "refused, as HTTP/1.1 refuses them" (trailersFromFields)

API: "Content-Length and Transfer-Encoding are refused, as HTTP/1.1
refuses them"; `FramingFieldInTrailers` is documented as "refused as
HTTP/1.1 refuses it".

Two problems. (a) `trailersFromFields` returns `Either Malformation
Fields`, and a `Malformation` is documented as "RST_STREAM PROTOCOL_ERROR";
"refused" elsewhere in the module means "answered with a status". The
word is wrong for the type. (b) HTTP/1.1 does not refuse them: RFC 9112
s7.1.2 gives `trailer-section = *( field-line CRLF )` and only says a
recipient "MAY selectively retain or discard the received trailer
fields"; RFC 9110 s6.5.1 puts the MUST NOT on the *sender* ("A sender
MUST NOT generate a trailer field unless..."). Rejecting them is a
permitted strictness, not an HTTP/1.1 requirement. Marked POLICY in
the tests.

### C4. `HostNames` doc vs `hostAllowed` doc on IPvFuture

`HostNames`: "IP addresses are always accepted, and IPvFuture never is
(P3)". `hostAllowed`: "IPvFuture is left to the caller, which refuses it
with its own reason." These are internally inconsistent about what
`hostAllowed` returns for an IPvFuture host. No RFC conflict; no test
assumes either.

### C5. `isNumericLookalike`: "RFC 1123 Section 2.1 says the top-level label of a host name 'will be alphabetic'"

The quoted sentence is in a DISCUSSION paragraph ("a valid host name can
never have the dotted-decimal form #.#.#.#, since at least the
highest-level component label will be alphabetic"), which is explanatory,
not a requirement, and is specifically about the dotted-decimal form.
The API's conclusion ("a server can safely reject such names") is a
policy; the citation slightly overstates its authority.

### C6. `connectTarget`: "port 0 cannot be connected to"

RFC 9110 s9.3.6 requires rejecting "an empty or invalid port number";
RFC 3986 `port = *DIGIT`, so "0" is syntactically a port. Whether 0 is
"invalid" is the library's reading; marked POLICY.

### C7. Ports above 65535 are a malformation, not a refusal

`:authority example.com:99999` is grammatically `uri-host ":" port`. The
API's `parseAuthority` rejects it ("cannot identify a TCP or UDP port"),
and in `requestFromFields` that becomes `Malformed (InvalidAuthority
AuthorityInvalidPort)`, a stream reset. RFC 9113 s8.3 reserves "malformed"
for "undefined or invalid pseudo-header fields"; a syntactically valid
authority the server cannot serve is closer to 400/421 territory. Tests
only assert rejection.

## Ambiguities

### A1. Missing authority: malformed or refused?

RFC 9114 s4.3.1: a request for http/https "MUST contain either an
:authority pseudo-header field or a Host header field"; s4.1.2 lists "the
absence of mandatory pseudo-header fields" as malformed, but :authority
is not in its "exactly one value for :method, :scheme, :path" list.
RFC 9113 says nothing; RFC 9112 s3.3 lets the server "reject the request
or determine whether a configured default applies". Reading 1: stream
error. Reading 2: 400. The API takes reading 2 (`Refused NoAuthority`).
Tests assert only rejection, plus a POLICY test for `Refused 400`.

### A2. `:path *` with a method other than OPTIONS

RFC 9113 s8.3.1 defines `*` only for OPTIONS; for GET it is not an
absolute-path either. Reading 1: an invalid `:path` value, hence
malformed (RFC 9113 s8.3). Reading 2: a well-formed request with a
target form that "MUST NOT be used with other methods" (RFC 9110 s7.1),
answered as HTTP/1.1 would ("SHOULD respond with ... 400", RFC 9112
s3.2). The API takes reading 2 (`Refused AsteriskNotOptions`). Tests
assert rejection; the refusal is POLICY.

### A3. Empty Host header without `:authority`

RFC 9114 s4.3.1: "If these fields are present, they MUST NOT be empty".
RFC 9112 s3.3: an empty Host makes the authority empty, after which "An
empty authority is replaced with the configured default". Reading 1:
reject (API: `Refused InvalidHost AuthorityEmptyHost`). Reading 2: use
`contextDefaultAuthority` (the `TargetContext` doc mentions "an empty one"
only for HTTP/1.0). Only the no-default case is tested (both readings
reject).

### A4. Host/`:authority` comparison: how much normalization?

RFC 9113 s8.3.1: "An origin server can apply any normalization method,
whereas other servers MUST perform scheme-based normalization". So
`Host: example.com:443` vs `:authority example.com` under https may be
equal (scheme-based) or different (case-only). Likewise `example.com.`
vs `example.com` (RFC 3986 s3.2.2 keeps the trailing dot significant,
but the API's `canonicalHost` equates them). Tests cover only
case-insensitivity and IPv6 textual forms, where every reading agrees,
and a differing port, which only scheme-based normalization could
equate when it is the default port (8080 is not).

### A5. `TE` value matching

RFC 9113 s8.2.2: TE "MUST NOT contain any value other than 'trailers'".
ABNF strings are case-insensitive, so `TE: Trailers` is arguably the
same value; `TE: trailers, trailers` contains no other value; an empty
`TE` (`#t-codings` permits zero elements) contains no value at all. The
API does not say. Not tested. `trailers;q=0.5` is tested as malformed
because `t-codings = "trailers" / ( transfer-coding [ weight ] )` gives
"trailers" no weight, so the element is not "trailers".

### A6. `//` at the start of `:path`

RFC 9113: `absolute-path = 1*( "/" segment )` allows `//a`. RFC 9114
names `path-absolute`, which does not. A shared parser must pick one;
the API's `Path` is `path-abempty`, so `//a` is presumably accepted.
Not tested.

### A7. Other CTL characters in field values

RFC 9110 s5.5: values with CR/LF/NUL "MUST either reject the message or
replace"; "other CTL characters are also invalid; however, recipients
MAY retain such characters". RFC 9113 s8.2.1: SHOULD validate per s5.5
and treat as malformed; the MUST list names only NUL/CR/LF. The API
rejects all CTLs. Tests for 0x01 and 0x7f expect malformed (the SHOULD
reading); a library that retained them would also be conformant.

### A8. OPTIONS with an empty path and a query

RFC 9110 s4.2.3 exempts "the target of an OPTIONS request" from the
empty-path-to-"/" rule; RFC 9112 s3.2.4 makes `*` the forwarded form
only when "the URI has an empty path and no query component". What an
OPTIONS target with empty path *and* a query normalizes to is not
stated; `normalizeEmptyPath OPTIONS` presumably leaves it. Not tested.

### A9. RFC 9651 decimal "-0.0" after rounding

Serializing -0.0001: step 2 rounds to 0; step 5 appends "-" if
"input_decimal is less than ... 0". Whether the sign test sees the
rounded or the original value decides "0.0" vs "-0.0". Not tested.

### A10. `:protocol` (extended CONNECT)

RFC 8441/9220 define `:protocol` only after SETTINGS_ENABLE_CONNECT_PROTOCOL
is negotiated; `requestFromFields` has no way to know that, so a test
expects it to be an undefined pseudo-header (malformed). If the library
implements extended CONNECT by accepting `:protocol` unconditionally,
that test will fail and the API should document it. (`mkRequest`'s doc
mentions extended CONNECT exists in HTTP/2 and HTTP/3.)

### A11. CONNECT with a Host header but no `:authority`

RFC 9113 s8.5 requires `:authority` for CONNECT; RFC 9114 s4.3.1 oddly
says `:authority` "MUST be omitted when translating from an HTTP/1.1
request that has a request target in a method-specific form", which
would include CONNECT and contradicts s4.4. Whether a CONNECT with only
`Host` is malformed or usable is not tested; the API's `MissingPseudoHeader`
reading is reasonable for HTTP/2.

### A12. Base64 edge cases

RFC 9651 s4.2.7 allows "=" anywhere in `b64_content` at the character
check, then defers to RFC 4648 decoding. `:a=b:` (pad in the middle)
and `:A:` (a lone 6-bit character) are tested as failures, the latter
because no RFC 4648 encoding produces it; the former is POLICY per the
API's "'=' only at the end".

## Gaps

### G1. No way to report a 400 alongside a malformation

RFC 9113 s8.2.1: "When a request message violates one of these
requirements, an implementation SHOULD generate a 400 (Bad Request)
status code ... unless ... the status code cannot be sent"; s8.1.1: "For
malformed requests, a server MAY send an HTTP response prior to closing
or resetting the stream." `Malformed` carries no status; whether the
protocol layer sends 400 before RST_STREAM is left to it. Not an API
conflict, but the SHOULD is not visible in the type.

### G2. Multiple `te: trailers` lines / combined TE values

The TE check is documented per value; how several `te` lines combine
(RFC 9110 s5.2 says into one comma list) is not stated. See A5.

### G3. `Host` in trailers

`trailersFromFields` documents Content-Length, Transfer-Encoding and TE.
RFC 9110 s6.5.1 says routing fields (Host) also "cannot be processed
outside the header section", but gives recipients no MUST. Behaviour for
`host` in trailers is undocumented and untested.

### G4. Cookie concatenation with an empty line

RFC 9113 s8.2.3 concatenates with "; ". A `cookie:` line with an empty
value would give `"; a=b"` under the literal rule. Undocumented; untested.

### G5. Priority: `parsePriorityParams` cannot signal PRIORITY_UPDATE parse failure as an error

RFC 9218 s7: "Failure to parse the Priority Field Value MAY be treated as
a connection error." The API returns `Nothing` and documents treating it
as absent, which is the other permitted option; the MAY is not available
through this function alone (the caller can act on `Nothing`). Fine as
is; noted for completeness.

### G6. `isDnsHostName` 253 vs RFC 1123's 255

RFC 1123 s2.1: "SHOULD handle host names of up to 255 characters". The
API's 253 derives from RFC 1034's 255-octet wire form (253 text
characters plus root). A 254-character name (which RFC 1123 says a host
SHOULD handle) is tested as rejected, following the API; this is the
API's documented limit, not a MUST violation.

## Assumptions

- `Parameters`, `List` and `Dictionary` are the list types
  `[(ByteString, BareItem)]`, `[Member]` and `[(ByteString, Member)]`
  (their definitions are blank in API.md; the type-check confirms list
  literals are accepted).
- `serializeList []` returns `Just ""` (API: "the empty string for no
  members"); RFC 9651 says omit the field, which is the caller's job.
- `combineFieldLines` joins with a comma, with or without a following SP
  (RFC 9110 s5.2's example uses ", "; s5.3 says "separated by a comma").
  The test accepts both.
- `requestFromFields` under `AnyRegName` accepts any reg-name, so most
  ControlData tests use that policy to keep host-name policy out of the
  way; `HostNamesOnly` tests are separate.
- The `Refused` status for `NoAuthority`, `RepeatedHost`, `InvalidHost`,
  `InvalidContentLength`, `MissingConnectPort`, `RefusedHostName` and
  `UnderscoreFieldName` is assumed to be 400, from the HTTP/1.1 MUSTs the
  API cites and from the `HostNames`/`UnderscoreFields` docs; only
  `MisdirectedScheme` is documented as 421. These are POLICY tests.
- `:scheme http` on an https connection is assumed accepted with an http
  target (the `contextScheme` doc only forbids the reverse); not tested
  because RFC 9110 s7.4 permits either.
- `:scheme ftp` on an origin server is assumed refused (RFC 9110 s7.4
  lets the server decide; the API's `MisdirectedScheme` is the only
  constructor that fits). Marked POLICY.
- Pseudo-header field values are assumed never stripped (API: "A
  pseudo-header field's value is not stripped: whitespace makes it
  invalid by its own syntax"), so whitespace tests on `:method`,
  `:scheme`, `:path` and `:authority` expect malformed and should pass
  even given C1.
- `hostAllowed` on an IPvFuture host is not asserted (C4).
- The IPv4-mapped IPv6 literal `[::ffff:127.0.0.1]` is assumed to parse
  as `IPv6 0 0x0000ffff7f000001` (RFC 3986 `ls32 = IPv4address`); it is
  compared as `HostIPv6`, not canonicalized to IPv4, because
  `requestFromFields` is not documented to apply `canonicalHost`.
- `responseToFields` renders `:status` as exactly three ASCII digits.
- A host name test builds a 253-character name as four 62-character
  labels plus a 1-character top label; the 254-character one uses a
  2-character top label. The top label is alphabetic so
  `isNumericLookalike` does not interfere.
