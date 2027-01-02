# Our server as the quic-interop-runner has it (docs/quic-design.md, step 6,
# part 6g): a container image, an archive for `podman load`. What the runner
# gives a server is in its quic.md: the case's name in TESTCASE, files in
# /www, a certificate in /certs; a case that we do not support is answered
# with status 127, which is asked for with a name it has just made up.
{ dockerTools, writeTextFile, runtimeShell, bashInteractive, coreutils, iproute2, ethtool, hyperdrive-hq }:
let
  endpoint = writeTextFile {
    name = "run-endpoint";
    executable = true;
    destination = "/bin/run_endpoint.sh";
    text = ''
      #!${runtimeShell}
      [ "$ROLE" = server ] || exit 127
      # the runner says only "transfer" in many cases: in those where the
      # client's address or port changes, where little may be sent before it is
      # validated, and where the link fails for a while
      case "$TESTCASE" in
        handshake|transfer|chacha20) options=any-port ;;
        http3) options="any-port h3" ;;
        retry) options="any-port retry" ;;
        multiconnect) options="any-port patient" ;;
        *) exit 127 ;;
      esac
      set -e
      # the simulator takes packets as they are, so their checksums must be
      # there; and it is the way to everywhere, our own network too. (The
      # simulator's own setup.sh wants a hostname that nixpkgs does not have.)
      ethtool -K eth0 tx off > /dev/null
      ip route replace 193.167.0.0/16 via 193.167.100.2
      ip route del 193.167.100.0/24
      ip -6 route replace fd00:cafe:cafe::/48 via fd00:cafe:cafe:100::2
      ip -6 route del fd00:cafe:cafe:100::/64
      mkdir -p "$QLOGDIR"
      exec hyperdrive-hq 443 /certs/cert.pem /certs/priv.key /www $options
    '';
  };
in dockerTools.buildLayeredImage {
  name = "localhost/interop/hyperdrive";
  tag = "pinned";
  contents = [ bashInteractive coreutils iproute2 ethtool hyperdrive-hq endpoint ];
  config = { Entrypoint = [ "/bin/run_endpoint.sh" ]; Env = [ "PATH=/bin" ]; };
}
