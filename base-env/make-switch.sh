#!/bin/bash

cd "$(dirname "$0")"

set -euo pipefail

if [[ -e "_opam" ]]; then
	echo "_opam present, refusing to proceed: mv to _opam.bak or delete _opam if last run failed"
	exit 1
fi

if ! compgen -G "_opam.bak*" > /dev/null; then
	echo "no _opam.bak* backup present, refusing to proceed"
	exit 1
fi

opam switch create . \
	--packages oxcaml-compiler.5.4.0-ox9 \
	--repos ox-b55228f98b=git+https://github.com/oxcaml/opam-repository.git#b55228f98b66180813286ab3b6719436efb29529,opam-378cbf69d4=git+https://github.com/ocaml/opam-repository.git#378cbf69d48ddfd03b359528011bf80d1a8d3118 \
	--no-install
eval $(opam env --switch .)

# optimized dune
OCAMLPARAM="_,O3=1" opam install -y dune.3.22.2+ox
opam install -y ocamlfind
