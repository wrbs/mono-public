(repos (
  (ox ((source (github oxcaml/opam-repository main))))
  (dune-overlays (
    (source (github dune-universe/opam-overlays master))
    ;; only include things explicitly that need the duniverse patch
    ;; (the repo has some old versions of things that switched to dune, but
    ;; because of how repo prioritization works this will cause us to pick up
    ;; old versions)
    (filter (
      include (
        astring
        cmdliner
        ocamlfind
        findlib
        fmt
        fpath
        jsonm
        logs
        num
        uchar
        uucp
        uunf
        xmlm
        uutf
        cmarkit
        seq)))))
  (opam ((source (github ocaml/opam-repository master))))))

(env (
  (arch            x86_64)
  (os              linux)
  (os_distribution linux)
  (os_family       linux)
  (os_version      system)))

(package_selection (
  ;; oxcaml-compiler is the real compiler package; ocaml-variants is a stub
  (include (
    (ocaml           = 5.4.0)
    (ocaml-variants  = 5.4.0+ox)
    (oxcaml-compiler = 5.4.0-ox9)))
  (include ((ocaml-lsp-server = 1.24.0+ox) ocamlformat))
  ;; the dune tool and the vendored dune libraries mono uses, from the same
  ;; source (see [use_source_of] below)
  (include (
    (dune     = 3.22.2+ox)
    (dune-rpc = 3.22.2+ox)
    (stdune   = 3.22.2+ox)))
  (include (cinaps))
  (include_all_matching_version
    ;; this is highly specialized for getting latest version of all JS packages
    ;; in ox, probably no other use case
    (in_repo ox)
    (of_     core))
  ;; the latest release dropped hardcaml_circuits (it moved to parameterised
  ;; libraries, which the release tooling doesn't export yet) and so everything
  ;; that depends on it: carry the last release of those against the rest
  (include (
    (hardcaml_axi                 = v0.18~preview.130.106+341)
    (hardcaml_circuits            = v0.18~preview.130.106+341)
    (hardcaml_computation_dsl     = v0.18~preview.130.106+341)
    (hardcaml_hobby_boards_demos  = v0.18~preview.130.106+341)
    (hardcaml_hobby_boards_kernel = v0.18~preview.130.106+341)
    (hardcaml_paper_demo          = v0.18~preview.130.106+341)
    (hardcaml_xilinx              = v0.18~preview.130.106+341)))
  ;; unnecesary dune-overlays matches (could complicate solver to resolve but
  ;; this works for now)
  (include (
    (astring >= 0.8.5)
    (logs    =  0.10.0+dune)
    (menhir  >  20200624)
    ;; newer uucp isn't in dune-overlays; patches/uuseg.patch is for 15.0.0
    (uucp    =  15.0.0+dune)
    (uuseg   =  15.0.0)))
  ;; not working
  (exclude (netsnmp torch ocaml_simd ppx_demo))
  ;; needs jingoo -> ppx_deriving, which oxcaml-patch-guards forbids for
  ;; oxcaml-compiler > 5.2.0minus25
  (exclude (ocaml_openapi_generator))
  (exclude (
    ;; opam memtrace doesn't work with compiler libs
    ecaml
    memtrace_viewer))
  ;; 6.0 beta too new
  (include (
    (cohttp       = 5.3.0)
    (cohttp-async = 5.3.0)))
  ;; custom for mono
  (include (decompress grace))))

;; the held-back hardcaml packages above pin exact versions of the rest of the
;; release, and only allow the compiler they were released with
(unconstrained (
  hardcaml_axi
  hardcaml_circuits
  hardcaml_computation_dsl
  hardcaml_hobby_boards_demos
  hardcaml_hobby_boards_kernel
  hardcaml_paper_demo
  hardcaml_xilinx))

(vendoring (
  (exclude_pkgs (
    ocamlbuild
    ocamlfind
    findlib
    dune-configurator
    ppxlib_ast
    ocamlformat-rpc-lib
    oxcaml-compiler))
  ;; avoid naming conflicts where oxcaml repo splits same source into different
  ;; packages with different patches
  (rename_dirs (
    ;; no dev-repo in their opam files to name the dir after
    (jsonrpc          ocaml-lsp)
    (lsp              ocaml-lsp)
    (ocaml-lsp-server ocaml-lsp)))
  ;; use another package's upstream source + patches, for when packages built from
  ;; the same source dir disagree
  (use_source_of (
    ;; one source dir, but only js_of_ocaml-compiler has a patch (an extra
    ;; library)
    (js_of_ocaml          js_of_ocaml-compiler)
    (js_of_ocaml-ppx      js_of_ocaml-compiler)
    (js_of_ocaml-runtime  js_of_ocaml-compiler)
    ;; only angstrom has an +ox version
    (angstrom-async angstrom)
    ;; the dune tree resolves to assorted versions, but it's one source dir so
    ;; build it all from stdune's source
    (chrome-trace    stdune)
    (dune            stdune)
    (dune-build-info stdune)
    (dune-rpc        stdune)
    (dyn             stdune)
    (fs-io           stdune)
    (ocamlc-loc      stdune)
    (ordering        stdune)
    (top-closure     stdune)
    (xdg             stdune)))
  ;; replace a package's upstream source (keeping its own patches)
  (source_overrides ())
  ;; exclude source dirs, no matter what packages provided them
  (exclude_dirs (ocaml bytes))
  ;; custom commands in the opam file that need to run before the build
  (prepare_commands (
   ;; as the dune-family opam build steps do: use the standalone csexp/pp
   ;; rather than dune's vendored copies (same module names)
   (dune_ ((rm -rf vendor/csexp vendor/pp)))
   (merlin (
      (rm
      -f
      src/ocaml/preprocess/parser_raw.ml
      src/ocaml/preprocess/parser_raw.mli
      src/ocaml/preprocess/parser_recover.ml
      src/ocaml/preprocess/parser_explain.ml
      src/ocaml/preprocess/parser_printer.ml
      src/ocaml/preprocess/menhirLib.ml
      src/ocaml/preprocess/menhirLib.mli
      src/sherlodoc/type_parser.ml
      src/sherlodoc/type_parser.mli)))))))
