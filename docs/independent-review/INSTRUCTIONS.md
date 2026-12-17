# Independent review of hyperdrive-semantics

You are reviewing a Haskell library, `hyperdrive-semantics`, the
version-independent HTTP semantics (RFC 9110) of an HTTP server. Your job
is to check it against the RFCs, independently: by reading the RFCs and
the library's documented API, never its implementation, tests or design
notes. The point is to catch places where its authors read the RFCs
wrongly, or where its documentation promises something the RFCs do not
support. Do not assume the API or its documentation is right.

## What you may read

Only the files in this directory:

- `API.md`: every module's export list, types, signatures and
  documentation, with the function bodies removed. Use only names that
  appear in export lists (some unexported helper signatures appear too).
- `rfc9110.txt` (HTTP Semantics), `rfc9112.txt` (HTTP/1.1),
  `rfc3986.txt` (URI syntax), `rfc5952.txt` (IPv6 text form),
  `rfc1123.txt` and `rfc952.txt` (host names), `rfc9113.txt` (HTTP/2),
  `rfc9114.txt` (HTTP/3), `rfc9651.txt` (Structured Field Values) and
  `rfc9218.txt` (Extensible Priorities).

You may fetch other RFCs as plain text from https://www.rfc-editor.org/
if one of these cites something you need. Do not read anything else on
this machine: not the repository at @REPO@, not its git
history, not its build directory or interface files (do not use
`ghc --show-iface`), and do not search the web for this project. If you
cannot decide something from these sources, say so in your notes rather
than looking further.

## Scope

Two earlier reviews covered methods, status codes, URI parsing, targets,
SafePath, `Message.hs`, `FieldSyntax.hs`, `Field.hs` and host comparison
and rendering in `URI.hs`. Concentrate on what has been added or changed
since:

1. `ControlData.hs`: requests and responses as HTTP/2 and HTTP/3 field
   lists. Pseudo-header fields and control data (RFC 9113 Section 8.3,
   RFC 9114 Section 4.3), field validity and malformed messages (RFC
   9113 Sections 8.1.1 and 8.2, RFC 9114 Sections 4.1.2 and 4.2),
   connection-specific fields, `:authority` against `Host`, CONNECT,
   trailers, and which failures are malformations (a stream error) and
   which are refusals answered with a status.
2. `StructuredField.hs`: Structured Field Values (RFC 9651), its parsing
   algorithms (Section 4.2) and serialization (Section 4.1), including
   combining field lines, failure, and the limits on each type.
3. `Priority.hs` (and `Priority` from `Hyperdrive.Priority`): the
   `Priority` field and PRIORITY_UPDATE values of RFC 9218 (Sections 4
   to 8): urgency and incremental, defaults, unknown and out-of-range
   parameters, and what a field that does not parse means.
4. `Target.hs`: `TargetContext`, `HostNames` and `hostAllowed`,
   `connectTarget`, `validForMethod`, `normalizeEmptyPath` (RFC 9110
   Sections 4.2, 7.1, 7.2 and 9.3.6; RFC 9112 Section 3.2 and 3.3),
   and host-name syntax (RFC 1123, RFC 952, RFC 3986 Section 3.2.2).
5. The handling of field names that
   contain an underscore (`UnderscoreFields`), and anything else whose
   documentation is new.

Report problems you notice anywhere else too.

## What to produce

1. `ReviewTests.hs`: a module `ReviewTests` exporting
   `reviewTests :: [(String, Bool)]`. Each entry is a test case: a
   description and whether the library behaves as the RFCs require. Each
   description cites the RFC and section and quotes the text that
   justifies the expected result. Write "POLICY" in the description when
   the expectation rests on a choice the API documents and the RFC permits
   but does not require. Cover the requirements (MUST, SHOULD, and the
   grammar) that apply to these APIs, and their edge cases, as thoroughly
   as you can: several hundred cases is reasonable. Where the RFC can be
   read more than one way, do not write a test that assumes one reading;
   put it in the notes instead.

   Run `./check.sh` to type-check the module against the compiled library,
   and fix it until it compiles. It does not run the tests, and you should
   not try to run them: your expectations must come from the RFCs, not
   from what the library does.

2. `REVIEW-NOTES.md`, with these sections:
   - **Conflicts**: places where the documentation contradicts the RFCs
     or claims more than they say. Quote both.
   - **Ambiguities**: places where the RFCs can be read in more than one
     way that matters here. Give each reading, which one the API seems to
     take, and what would differ.
   - **Gaps**: requirements on these APIs that the API does not seem to
     meet or to give a way to meet.
   - **Assumptions**: what you had to assume where the documentation is
     silent, so that the tests can be judged.

When you finish, reply with a short summary: how many test cases, and the
most important points from your notes.
