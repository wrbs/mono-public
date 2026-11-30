(ox (
  (full_repo
   git+https://github.com/oxcaml/opam-repository.git#b55228f98b66180813286ab3b6719436efb29529)
  (single_file_http
   https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/)))

(dune-overlays (
  (full_repo
   git+https://github.com/dune-universe/opam-overlays.git#393c219a4234da1b575581baf8bfa7b87869086a)
  (single_file_http
   https://raw.githubusercontent.com/dune-universe/opam-overlays/393c219a4234da1b575581baf8bfa7b87869086a/)
  (filter (
    Include (
      astring
      cmarkit
      cmdliner
      findlib
      fmt
      fpath
      jsonm
      logs
      num
      ocamlfind
      seq
      uchar
      uucp
      uunf
      uutf
      xmlm)))))

(opam (
  (full_repo
   git+https://github.com/ocaml/opam-repository.git#378cbf69d48ddfd03b359528011bf80d1a8d3118)
  (single_file_http
   https://raw.githubusercontent.com/ocaml/opam-repository/378cbf69d48ddfd03b359528011bf80d1a8d3118/)))
