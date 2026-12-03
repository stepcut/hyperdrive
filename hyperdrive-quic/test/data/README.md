# Test data

`rfc9000.txt` is a copy of the RFC in `.duvet/specifications/`, so that
the tests can read the sample encodings (Appendix A) from the published
text. The package is built from this directory alone, so it cannot read
duvet's copy. `nix flake check` fails if the two differ.
