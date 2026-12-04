# ngtcp2 from nixpkgs (the same pinned source), built as static
# libraries with their internal headers installed, for the differential
# tests (scripts/differential-ngtcp2): hyperdrive-quic's codecs against
# libngtcp2, and hyperdrive-tls's key derivation against its OpenSSL
# crypto backend (through nix/ngtcp2-derive.c, a separate program, since
# OpenSSL and AWS-LC cannot share a process). The shared libraries hide
# the frame decoder and the derivation; a static archive still links
# against hidden symbols.
{ ngtcp2, openssl }:
ngtcp2.overrideAttrs (old: {
  pname = "ngtcp2-internal";
  buildInputs = [ openssl ];
  cmakeFlags = [
    "-DENABLE_LIB_ONLY=ON"
    "-DENABLE_SHARED_LIB=OFF"
    "-DENABLE_STATIC_LIB=ON"
    "-DENABLE_OPENSSL=ON"
  ];
  doCheck = false;
  postInstall = ''
    mkdir -p $dev/include/ngtcp2-internal
    cp ../lib/*.h $dev/include/ngtcp2-internal/
    cp ../crypto/shared.h $dev/include/ngtcp2-internal/crypto_shared.h
  '';
})
