# ngtcp2's example client, speaking HTTP/0.9 (hq-interop) rather than
# HTTP/3, for scripts/interop-clients. nixpkgs builds the examples but does
# not install them, and HTTP/0.9 is a choice made when they are compiled.
{ ngtcp2, patchelf }:
ngtcp2.overrideAttrs (old: {
  pname = "ngtcp2-hq-client";
  outputs = [ "out" "dev" "doc" ];
  doCheck = false;
  nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ patchelf ];
  postPatch = (old.postPatch or "") + ''
    sed -i 's/http3_client_proto_codec/hq_client_proto_codec/g' examples/CMakeLists.txt
    sed -i '/set_target_properties(osslclient/,/)/s/HTTP3_PROTO_CODEC/HQ_PROTO_CODEC/' examples/CMakeLists.txt
  '';
  postInstall = (old.postInstall or "") + ''
    install -Dm755 "$(find . -name osslclient -type f | head -1)" $out/bin/ngtcp2-hq-client
    patchelf --shrink-rpath --allowed-rpath-prefixes /nix/store $out/bin/ngtcp2-hq-client
    patchelf --add-rpath $out/lib $out/bin/ngtcp2-hq-client
  '';
})
