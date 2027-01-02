# Test data

`rfc9204.txt` is a copy of the RFC in `.duvet/specifications/`, so that
the tests can read the static table (Appendix A) and the example of
Appendix B.1 from the published text. The package is built from this
directory alone, so it cannot read duvet's copy. `nix flake check` fails
if the two differ.
