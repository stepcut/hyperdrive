{
  description = "hyperdrive: a high-assurance HTTP server";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  # HPACK encodings of real header sets by several implementations, for
  # hyperdrive-http2's tests (MIT licence)
  inputs.hpack-test-case = { url = "github:http2jp/hpack-test-case"; flake = false; };
  # QPACK encodings of real header lists by several implementations, for
  # hyperdrive-http3's tests (MIT licence)
  inputs.qifs = { url = "github:qpackers/qifs"; flake = false; };
  # the httpwg's tests of structured fields (RFC 9651), for
  # hyperdrive-semantics's parser and serializer (BSD licence)
  inputs.structured-field-tests = { url = "github:httpwg/structured-field-tests"; flake = false; };
  # tlsfuzzer, Red Hat's TLS conformance and attack scripts, and the TLS
  # library it is built on, for scripts/tlsfuzzer (LGPL 2.1)
  inputs.tlsfuzzer = { url = "github:tlsfuzzer/tlsfuzzer/51aad6e9ae42f5b045fa9b76129fe0746631784d"; flake = false; };
  inputs.tlslite-ng = { url = "github:tlsfuzzer/tlslite-ng/v0.9.0b2"; flake = false; };

  outputs = { self, nixpkgs, hpack-test-case, qifs, structured-field-tests, tlsfuzzer, tlslite-ng }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f system nixpkgs.legacyPackages.${system});

      # GHC 9.14: 9.10.3's runtime left threads blocked on a black hole
      # with no wake-up (hyperdrive-tls-tests hung about 3% of runs under
      # load; none in 200 on 9.14.1)
      haskellPackages = pkgs: pkgs.haskell.packages.ghc914.extend (final: prev: {
        # documentation for our packages only, which checks that it
        # builds: nothing for GHC 9.14 is in the binary cache, so CI builds
        # every dependency, and haddock has hung on two of them (StateVar,
        # tasty-hunit) until the job's 90 minutes ran out
        mkDerivation = args: prev.mkDerivation (args // {
          doHaddock = if pkgs.lib.hasPrefix "hyperdrive" (args.pname or "") then args.doHaddock or true else false; });
        # the differential tests run Python's ipaddress module; the tests
        # read the structured-field corpus from SF_TESTS
        hyperdrive-semantics = (pkgs.haskell.lib.addTestToolDepends
          (final.callCabal2nix "hyperdrive-semantics" ./hyperdrive-semantics { }) [ pkgs.python3 ]).overrideAttrs
          (_: { SF_TESTS = "${structured-field-tests}"; });
        hyperdrive-abnf = final.callCabal2nix "hyperdrive-abnf" ./hyperdrive-abnf { };
        hyperdrive-schedule = final.callCabal2nix "hyperdrive-schedule" ./hyperdrive-schedule { };
        hyperdrive-hpack-codec = final.callCabal2nix "hyperdrive-hpack-codec" ./hyperdrive-hpack-codec { };
        hyperdrive-http1 = final.callCabal2nix "hyperdrive-http1" ./hyperdrive-http1 { };
        # the tests read the hpack-test-case corpus from HPACK_TEST_CASE
        hyperdrive-http2 = (final.callCabal2nix "hyperdrive-http2" ./hyperdrive-http2 { }).overrideAttrs
          (_: { HPACK_TEST_CASE = "${hpack-test-case}"; });
        # the tests read the QIF corpus from QIFS
        hyperdrive-http3 = (final.callCabal2nix "hyperdrive-http3" ./hyperdrive-http3 { }).overrideAttrs
          (_: { QIFS = "${qifs}"; });
        hyperdrive-quic = final.callCabal2nix "hyperdrive-quic" ./hyperdrive-quic { };
        hyperdrive-quic-shell = final.callCabal2nix "hyperdrive-quic-shell" ./hyperdrive-quic-shell { };
        # the UDP socket's tests make a network namespace, with unshare and ip
        hyperdrive-server = pkgs.haskell.lib.addTestToolDepends
          (final.callCabal2nix "hyperdrive-server" ./hyperdrive-server { })
          (pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [ pkgs.util-linux pkgs.iproute2 ]);
        # AWS-LC's libraries as nixpkgs names them (D3)
        hyperdrive-tls = final.callCabal2nix "hyperdrive-tls" ./hyperdrive-tls {
          libssl-awslc = pkgs.aws-lc; libcrypto-awslc = pkgs.aws-lc; };
        # not checked: run with `nix develop .#bench -c scripts/bench`
        hyperdrive-bench = final.callCabal2nix "hyperdrive-bench" ./bench { };
      });

      # The benchmark application on ntex (bench/ntex), with one of
      # ntex's reactors. Nothing else refers to it, so only
      # `nix develop .#bench-ntex` builds it, or fetches Rust.
      benchNtex = pkgs: reactor: pkgs.rustPlatform.buildRustPackage {
        pname = "bench-ntex-${reactor}";
        version = "0.1.0";
        src = ./bench/ntex;
        cargoLock.lockFile = ./bench/ntex/Cargo.lock;
        buildFeatures = [ reactor ];
        postInstall = "mv $out/bin/bench-ntex $out/bin/bench-ntex-${reactor}";
      };

      # Python with aioquic 1.3.0, the peer of part 3.4's interop tests
      aioquicPython = pkgs: pkgs.python3.withPackages (p: [ p.aioquic ]);

      # what scripts/interop-clients runs
      interopClients = pkgs: let p = self.packages.${pkgs.stdenv.hostPlatform.system}; in
        [ p.ngtcp2-hq-client p.ngtcp2-h3-client p.h3spec-released (pkgs.curl.override { http3Support = true; })
          (aioquicPython pkgs) pkgs.util-linux pkgs.iproute2 ];

      benchTools = pkgs: [
        (haskellPackages pkgs).hyperdrive-bench
        pkgs.wrk
        pkgs.nghttp2 # h2load: scripts/compare-h2
        pkgs.util-linux # taskset
        pkgs.python3
        pkgs.openssl # certificates for TLS=1
      ];
    in {
      packages = forAllSystems (system: pkgs: {
        bench-ntex-uring = benchNtex pkgs "uring";
        bench-ntex-polling = benchNtex pkgs "polling";
        duvet = pkgs.callPackage ./nix/duvet.nix { };
        ngtcp2-internal = pkgs.callPackage ./nix/ngtcp2-internal.nix { };
        # ngtcp2's QUIC key derivation as a program (nix/ngtcp2-derive.c)
        ngtcp2-derive = let n = self.packages.${pkgs.stdenv.hostPlatform.system}.ngtcp2-internal; in
          pkgs.runCommandCC "ngtcp2-derive" { buildInputs = [ n.dev n pkgs.openssl ]; } ''
            mkdir -p $out/bin
            $CC -O1 -Wall -Werror ${./nix/ngtcp2-derive.c} -o $out/bin/ngtcp2-derive \
              -lngtcp2_crypto_ossl -lngtcp2 -lssl -lcrypto
          '';
        hyperdrive-semantics = (haskellPackages pkgs).hyperdrive-semantics;
        hyperdrive-abnf = (haskellPackages pkgs).hyperdrive-abnf;
        hyperdrive-schedule = (haskellPackages pkgs).hyperdrive-schedule;
        hyperdrive-hpack-codec = (haskellPackages pkgs).hyperdrive-hpack-codec;
        hyperdrive-http1 = (haskellPackages pkgs).hyperdrive-http1;
        hyperdrive-http2 = (haskellPackages pkgs).hyperdrive-http2;
        hyperdrive-http3 = (haskellPackages pkgs).hyperdrive-http3;
        hyperdrive-quic = (haskellPackages pkgs).hyperdrive-quic;
        hyperdrive-quic-shell = (haskellPackages pkgs).hyperdrive-quic-shell;
        hyperdrive-server = (haskellPackages pkgs).hyperdrive-server;
        hyperdrive-tls = (haskellPackages pkgs).hyperdrive-tls;
        hyperdrive-bench = (haskellPackages pkgs).hyperdrive-bench;
      } // nixpkgs.lib.optionalAttrs (system == "x86_64-linux") {
        # the server that other people's QUIC clients are tested against
        # (docs/quic-design.md, step 6, part 6e), and two of them. h3spec's
        # program is for x86_64-linux only. The server is compiled against
        # the package as it is, rather than by the package's flag, which
        # would build the library a second time; its options are those of
        # hyperdrive-server.cabal
        hyperdrive-hq = pkgs.runCommand "hyperdrive-hq" {
          nativeBuildInputs = [ ((haskellPackages pkgs).ghcWithPackages (p: [ p.hyperdrive-server ])) ];
        } ''
          mkdir -p $out/bin
          ghc -XGHC2021 -Wall -O2 -threaded -rtsopts "-with-rtsopts=-N4 -A8m" \
            -outputdir objects -i${./hyperdrive-server/hq} ${./hyperdrive-server/hq}/Serve.hs -o $out/bin/hyperdrive-hq
        '';
        ngtcp2-hq-client = pkgs.callPackage ./nix/ngtcp2-hq-client.nix { };
        ngtcp2-h3-client = pkgs.callPackage ./nix/ngtcp2-hq-client.nix { http3 = true; };
        h3spec-released = pkgs.callPackage ./nix/h3spec.nix { };
        # for scripts/interop-runner: the server as the
        # quic-interop-runner wants it, and the runner
        interop-image = pkgs.callPackage ./nix/interop-image.nix {
          inherit (self.packages.${pkgs.stdenv.hostPlatform.system}) hyperdrive-hq; };
        quic-interop-runner = pkgs.callPackage ./nix/interop-runner.nix { };
      });

      # `nix flake check` builds the packages (which runs their test
      # suites) and checks requirement coverage. Mutation testing is too
      # slow for every check; run scripts/mutation-test separately.
      checks = forAllSystems (system: pkgs: {
        hyperdrive-semantics = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-semantics;
        hyperdrive-abnf = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-abnf;
        hyperdrive-schedule = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-schedule;
        hyperdrive-hpack-codec = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-hpack-codec;
        hyperdrive-http1 = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-http1;
        hyperdrive-http2 = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-http2;
        hyperdrive-http3 = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-http3;
        hyperdrive-quic = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-quic;
        hyperdrive-quic-shell = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-quic-shell;
        hyperdrive-server = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-server;
        hyperdrive-tls = self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-tls;

        # the handshake against aioquic over loopback UDP
        # (docs/quic-design.md, part 3.4): hyperdrive-quic-shell with its
        # interop suite, Python with aioquic, and the peer script, which
        # is outside the package's source
        interop-aioquic = pkgs.haskell.lib.overrideCabal
          self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-quic-shell (old: {
            pname = "hyperdrive-quic-shell-interop";
            # the documentation is the package's own check's
            doHaddock = false;
            configureFlags = (old.configureFlags or [ ]) ++ [ "-finterop" ];
            # callCabal2nix read the suite's dependencies with the flag off
            testHaskellDepends = (old.testHaskellDepends or [ ]) ++ [ (haskellPackages pkgs).network ];
            testToolDepends = (old.testToolDepends or [ ]) ++ [ (aioquicPython pkgs) ];
            preCheck = (old.preCheck or "") + ''
              export AIOQUIC_PEER=${./scripts/aioquic-peer}
            '';
          });

      } // nixpkgs.lib.optionalAttrs (system == "x86_64-linux") {
        # the server against ngtcp2's client and h3spec, over a network of
        # its own (docs/quic-design.md, step 6, part 6e). It needs the
        # kernel's sch_netem
        interop-clients = pkgs.runCommand "interop-clients" {
          nativeBuildInputs = interopClients pkgs;
        } ''
          mkdir -p hyperdrive-server/test scripts
          cp -r ${./hyperdrive-server/test/data} hyperdrive-server/test/data
          cp ${./scripts/interop-clients} scripts/interop-clients
          cp ${./scripts/aioquic-h3} scripts/aioquic-h3
          export HYPERDRIVE_HQ=${self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-hq}/bin/hyperdrive-hq
          python3 scripts/interop-clients
          touch $out
        '';
      } // {
        # the differential tests against ngtcp2 (docs/quic-design.md, "The
        # codecs against ngtcp2", part 3d-ii's streams, and "Key
        # derivation against ngtcp2"): the flagged suites alone, against
        # ngtcp2's static library and internal headers (Fable's audit of
        # part 3d, M1)
        differential-ngtcp2 = let n = self.packages.${pkgs.stdenv.hostPlatform.system}.ngtcp2-internal; in
          pkgs.haskell.lib.overrideCabal
            self.packages.${pkgs.stdenv.hostPlatform.system}.hyperdrive-quic (old: {
              pname = "hyperdrive-quic-ngtcp2";
              doHaddock = false;
              configureFlags = (old.configureFlags or [ ]) ++ [ "-fngtcp2" ];
              testSystemDepends = (old.testSystemDepends or [ ]) ++ [ n.dev n ];
              testTargets = [ "hyperdrive-quic-ngtcp2" ];
            });
        differential-ngtcp2-tls = let p = self.packages.${pkgs.stdenv.hostPlatform.system}; in
          pkgs.haskell.lib.overrideCabal p.hyperdrive-tls (old: {
            pname = "hyperdrive-tls-ngtcp2";
            doHaddock = false;
            configureFlags = (old.configureFlags or [ ]) ++ [ "-fngtcp2" ];
            testTargets = [ "hyperdrive-tls-ngtcp2" ];
            preCheck = (old.preCheck or "") + ''
              export NGTCP2_DERIVE=${p.ngtcp2-derive}/bin/ngtcp2-derive
            '';
          });

        # hyperdrive-abnf's, -hpack-codec's, -http2's, -http3's, -quic's, -quic-shell's and -tls's tests read RFCs from
        # their own copies, which must be the text duvet checks citations
        # against.
        abnf-test-data = pkgs.runCommand "abnf-test-data" { } ''
          for f in ${./hyperdrive-abnf/test/data}/rfc*.txt; do
            cmp "$f" ${./.duvet/specifications/www.rfc-editor.org/rfc}/"$(basename "$f")"
          done
          touch $out
        '';
        http2-test-data = pkgs.runCommand "http2-test-data" { } ''
          for f in ${./hyperdrive-http2/test/data}/rfc*.txt ${./hyperdrive-http3/test/data}/rfc*.txt ${./hyperdrive-hpack-codec/test/data}/rfc*.txt ${./hyperdrive-quic/test/data}/rfc*.txt ${./hyperdrive-quic-shell/test/data}/rfc*.txt ${./hyperdrive-tls/test/data}/rfc*.txt; do
            cmp "$f" ${./.duvet/specifications/www.rfc-editor.org/rfc}/"$(basename "$f")"
          done
          touch $out
        '';

        # Fails if any citation does not match the text of its RFC, or if
        # requirement coverage differs from the committed snapshot.
        duvet = pkgs.runCommand "duvet-report" {
          nativeBuildInputs = [ self.packages.${pkgs.stdenv.hostPlatform.system}.duvet ];
        } ''
          cp -r ${self} src
          chmod -R u+w src
          cd src
          duvet report --ci
          touch $out
        '';
      });

      devShells = forAllSystems (system: pkgs: {
        default = (haskellPackages pkgs).shellFor {
          packages = p: [ p.hyperdrive-schedule p.hyperdrive-hpack-codec p.hyperdrive-semantics p.hyperdrive-abnf p.hyperdrive-http1 p.hyperdrive-http2 p.hyperdrive-http3 p.hyperdrive-quic p.hyperdrive-quic-shell p.hyperdrive-server p.hyperdrive-tls ];
          nativeBuildInputs = [
            pkgs.cabal-install
            pkgs.python3 # for scripts/mutation-test
            self.packages.${pkgs.stdenv.hostPlatform.system}.duvet
          ] ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [
            pkgs.util-linux pkgs.iproute2 # for hyperdrive-server's UDP tests
          ];
          HPACK_TEST_CASE = "${hpack-test-case}";
          QIFS = "${qifs}";
          SF_TESTS = "${structured-field-tests}";
        };
        # the default shell with llhttp's C library, for the differential
        # tests against it: scripts/differential-llhttp
        # (and the other parsers of scripts/differential-http1: h11, Go)
        llhttp = self.devShells.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
          buildInputs = old.buildInputs ++ [ pkgs.llhttp ];
          nativeBuildInputs = [ (pkgs.python3.withPackages (p: [ p.h11 ])) pkgs.go ] ++ old.nativeBuildInputs;
        });
        # the default shell with nghttp2's C library, for the differential
        # tests of HPACK against it: scripts/differential-nghttp2
        nghttp2 = self.devShells.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
          buildInputs = old.buildInputs ++ [ pkgs.nghttp2.dev pkgs.nghttp2.lib ];
        });
        # the default shell with nghttp3's C library, for the differential
        # tests of QPACK against it: scripts/differential-nghttp3
        nghttp3 = self.devShells.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
          buildInputs = old.buildInputs ++ [ pkgs.nghttp3.dev pkgs.nghttp3 ];
        });
        # the default shell with ngtcp2's library and internal headers, for
        # the differential tests of the QUIC codecs: scripts/differential-ngtcp2
        ngtcp2 = let p = self.packages.${pkgs.stdenv.hostPlatform.system}; n = p.ngtcp2-internal; in
          self.devShells.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
            buildInputs = old.buildInputs ++ [ n.dev n ];
            NGTCP2_DERIVE = "${p.ngtcp2-derive}/bin/ngtcp2-derive";
          });
        # the default shell with Python and aioquic, for the handshake
        # against aioquic: scripts/interop-aioquic
        interop = self.devShells.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
          # first, so that its python3 is the one found
          nativeBuildInputs = [ (aioquicPython pkgs) ] ++ old.nativeBuildInputs;
        });
      } // nixpkgs.lib.optionalAttrs (system == "x86_64-linux") {
        # the default shell with ngtcp2's client and h3spec, for the server
        # against other people's clients: scripts/interop-clients
        interop-clients = self.devShells.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
          nativeBuildInputs = old.nativeBuildInputs ++ interopClients pkgs;
        });
        # the quic-interop-runner and what it runs, without our packages, so
        # that CI can build those once: scripts/interop-runner
        interop-runner = pkgs.mkShell {
          packages = [
            (pkgs.python3.withPackages (p: [ p.pycryptodome p.termcolor p.prettytable ]))
            pkgs.podman pkgs.docker-client pkgs.wireshark-cli pkgs.openssl
          ];
          INTEROP_RUNNER = "${self.packages.${pkgs.stdenv.hostPlatform.system}.quic-interop-runner}";
        };
      } // {
        # the default shell with h2spec, for conformance over h2c:
        # nix develop .#h2spec -c scripts/h2spec
        h2spec = self.devShells.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
          nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.h2spec ];
        });
        # tlsfuzzer against the TLS listener: nix develop .#tlsfuzzer -c
        # scripts/tlsfuzzer. python-ecdsa is marked insecure for its timing
        # side channels, which do not matter in a test client.
        tlsfuzzer = self.devShells.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
          # first, so that its python3 is the one found
          nativeBuildInputs = [
            (pkgs.python3.withPackages (p: [ (p.ecdsa.overrideAttrs (o: { meta = o.meta // { knownVulnerabilities = [ ]; }; })) ]))
          ] ++ old.nativeBuildInputs;
          TLSFUZZER = "${tlsfuzzer}";
          TLSLITE = "${tlslite-ng}";
        });
        # TLS clients to try a server by hand: curl, nghttp and h2load,
        # openssl s_client (docs/tls-spike-design.md, S6; the spike's
        # scripts/tls-spike went in 22905d5): nix develop .#tls
        tls = self.devShells.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
          nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.curl pkgs.nghttp2 pkgs.openssl ];
        });
        # benchmarks against warp: nix develop .#bench -c scripts/bench
        bench = pkgs.mkShell { packages = benchTools pkgs; };
        # the same, and ntex (Rust) with io_uring and with epoll:
        # SERVERS="hyperdrive ntex-uring ntex-polling" nix develop .#bench-ntex -c scripts/bench
        bench-ntex = pkgs.mkShell {
          packages = benchTools pkgs ++ [ (benchNtex pkgs "uring") (benchNtex pkgs "polling") ];
        };
      });
    };
}
