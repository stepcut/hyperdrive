# h3spec, Kazu Yamamoto's conformance tests for QUIC and HTTP/3 servers, as
# released: nixpkgs marks its package broken.
{ stdenv, fetchurl, autoPatchelfHook, gmp, zlib, libffi, numactl }:
stdenv.mkDerivation {
  pname = "h3spec";
  version = "0.1.15";
  dontUnpack = true;
  src = fetchurl {
    url = "https://github.com/kazu-yamamoto/h3spec/releases/download/v0.1.15/h3spec-linux-x86_64";
    sha256 = "c3c5f497153f4ba81f82023791ba7f9a4bc46d4141211e614196f141c5996830";
  };
  nativeBuildInputs = [ autoPatchelfHook ];
  buildInputs = [ gmp zlib stdenv.cc.cc.lib libffi numactl ];
  installPhase = "install -Dm755 $src $out/bin/h3spec";
  meta.platforms = [ "x86_64-linux" ];
}
