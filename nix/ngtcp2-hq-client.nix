# ngtcp2's example client, speaking HTTP/0.9 (hq-interop) rather than
# HTTP/3, for scripts/interop-clients. nixpkgs builds the examples but does
# not install them, and HTTP/0.9 is a choice made when they are compiled.
# With http3, the client as it comes, as ngtcp2-h3-client.
{ lib, ngtcp2, patchelf, http3 ? false }:
let name = if http3 then "ngtcp2-h3-client" else "ngtcp2-hq-client"; in
ngtcp2.overrideAttrs (old: {
  pname = name;
  outputs = [ "out" "dev" "doc" ];
  doCheck = false;
  nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ patchelf ];
  postPatch = (old.postPatch or "") + lib.optionalString (!http3) ''
    sed -i 's/http3_client_proto_codec/hq_client_proto_codec/g' examples/CMakeLists.txt
    sed -i '/set_target_properties(osslclient/,/)/s/HTTP3_PROTO_CODEC/HQ_PROTO_CODEC/' examples/CMakeLists.txt
  '';
  postInstall = (old.postInstall or "") + ''
    install -Dm755 "$(find . -name osslclient -type f | head -1)" $out/bin/${name}
    patchelf --shrink-rpath --allowed-rpath-prefixes /nix/store $out/bin/${name}
    patchelf --add-rpath $out/lib $out/bin/${name}
  '';
})
