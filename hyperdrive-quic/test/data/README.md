# Test data

`rfc9000.txt` and `rfc9001.txt` are copies of the RFCs in
`.duvet/specifications/`, so that the tests can read the samples of
their Appendix A from the published text. The package is built from
this directory alone, so it cannot read duvet's copies. `nix flake
check` fails if they differ.
