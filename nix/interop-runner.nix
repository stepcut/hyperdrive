# The quic-interop-runner at a fixed commit, for scripts/interop-runner,
# changed in this alone:
#
# * it knows our server and the clients of interop-images.json, by the names
#   that the script gives their images, so that it fetches none itself;
# * podman stands in for Docker, without privileges: its API has no names for
#   interfaces yet (they come out right, as podman orders networks by name),
#   and an ordinary user may not lock 64 MiB of memory;
# * what the containers leave is removed in podman's user namespace, where
#   the runner would fetch another image to do it as root;
# * its names for files are of hexadecimal digits: the package it has them
#   from is not in nixpkgs.
{ lib, runCommand, fetchFromGitHub, writeText }:
let
  source = fetchFromGitHub {
    owner = "quic-interop";
    repo = "quic-interop-runner";
    rev = "1458e18e271c55dae8acc972ee54714296b60c8f";
    hash = "sha256-UovWY+L+jlawJiMX0QfKe37TkGmv4T13x5d/HlJ/8kE=";
  };
  clients = removeAttrs (lib.importJSON ./interop-images.json) [ "sim" ];
  implementations = writeText "implementations_quic.json" (builtins.toJSON (
    { hyperdrive = { image = "localhost/interop/hyperdrive:pinned"; url = ""; role = "server"; }; }
    // lib.mapAttrs (name: _: { image = "localhost/interop/${name}:pinned"; url = ""; role = "client"; }) clients));
  slugs = writeText "unique_random_slugs.py" ''
    import secrets


    def generate_slug():
        return "file-" + secrets.token_hex(8)
  '';
in runCommand "quic-interop-runner" { } ''
  cp -r ${source} $out
  chmod -R u+w $out
  cd $out
  patchShebangs certs.sh
  cp ${implementations} implementations_quic.json
  cp ${slugs} unique_random_slugs.py
  substituteInPlace docker-compose.yml \
    --replace-fail "image: martenseemann/quic-network-simulator" "image: localhost/interop/sim:pinned"
  sed -i -e '/^ *interface_name: /d' -e '/^ *ulimits:$/d' -e '/^ *memlock: /d' docker-compose.yml
  ! grep -E 'interface_name|ulimits|memlock' docker-compose.yml
  patch -p1 < ${./interop-runner.patch}
''
