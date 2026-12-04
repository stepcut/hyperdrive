# ngtcp2 from nixpkgs (the same pinned source), built as a static
# library with its internal headers installed, for the differential
# tests of hyperdrive-quic's codecs (scripts/differential-ngtcp2). The
# shared library hides the frame decoder; a static archive still links
# against hidden symbols.
{ ngtcp2 }:
ngtcp2.overrideAttrs (old: {
  pname = "ngtcp2-internal";
  buildInputs = [ ];
  cmakeFlags = [
    "-DENABLE_LIB_ONLY=ON"
    "-DENABLE_SHARED_LIB=OFF"
    "-DENABLE_STATIC_LIB=ON"
    "-DENABLE_OPENSSL=OFF"
  ];
  doCheck = false;
  postInstall = ''
    mkdir -p $dev/include/ngtcp2-internal
    cp ../lib/*.h $dev/include/ngtcp2-internal/
  '';
})
