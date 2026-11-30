((cmarkit 0.3.0+ox)
 ((
   ocaml
   pkg/pkg.ml
   build
   --dev-pkg
   %{dev}%
   --with-cmdliner
   %{cmdliner:installed}%)))

((dune 3.22.2+ox)
 ((ocaml boot/bootstrap.ml -j (jobs))
  (./_boot/dune.exe
   build
   dune.install
   --release
   --profile
   dune-bootstrap
   -j
   (jobs))))

((dune-rpc 3.22.2+ox)
 (((dune subst) :if dev)
  (rm -rf vendor/csexp)
  (rm -rf vendor/pp)
  (dune build -p (name) -j (jobs) @install (@doc :if with-doc))))

((dyn 3.22.2+ox)
 (((dune subst) :if dev)
  (rm -rf vendor/csexp)
  (rm -rf vendor/pp)
  (dune build -p (name) -j (jobs) @install (@doc :if with-doc))))

((fs-io 3.22.2+ox)
 (((dune subst) :if dev)
  (rm -rf vendor/csexp)
  (rm -rf vendor/pp)
  (dune build -p (name) -j (jobs) @install (@doc :if with-doc))))

((lwt 6.0.0+ox)
 (((dune subst) :if dev)
  (dune exec -p
    (name)
    src/unix/config/discover.exe
    --
    --save
    --use-libev
    %{conf-libev:installed}%)
  (dune build -p
    (name)
    -j
    (jobs)
    @install
    (@runtest :if with-test)
    (@doc     :if with-doc))))

((ocamlc-loc 3.22.2+ox)
 (((dune subst) :if dev)
  (rm -rf vendor/csexp)
  (rm -rf vendor/pp)
  (dune build -p (name) -j (jobs) @install (@doc :if with-doc))))

((ordering 3.22.2+ox)
 (((dune subst) :if dev)
  (rm -rf vendor/csexp)
  (rm -rf vendor/pp)
  (dune build -p (name) -j (jobs) @install (@doc :if with-doc))))

((stdune 3.22.2+ox)
 (((dune subst) :if dev)
  (rm -rf vendor/csexp)
  (rm -rf vendor/pp)
  (dune build -p (name) -j (jobs) @install (@doc :if with-doc))))

((top-closure 3.22.2+ox)
 (((dune subst) :if dev)
  (rm -rf vendor/csexp)
  (rm -rf vendor/pp)
  (dune build -p (name) -j (jobs) @install (@doc :if with-doc))))

((topkg 1.1.1+ox)
 ((ocaml pkg/pkg.ml build --pkg-name (name) --dev-pkg %{dev}%)))

((uutf 1.0.4+ox)
 ((
   ocaml
   pkg/pkg.ml
   build
   --dev-pkg
   %{dev}%
   --with-cmdliner
   %{cmdliner:installed}%)))

((zarith 1.14+ox1) ((./configure) ((make))))

((dune-build-info 3.20.2)
 (((dune subst) :if dev)
  (rm -rf vendor/csexp)
  (rm -rf vendor/pp)
  (dune build -p (name) -j (jobs) @install (@doc :if with-doc))))

((react 1.2.2) ((ocaml pkg/pkg.ml build --dev-pkg %{dev}%)))

((uuseg 15.0.0)
 ((
   ocaml
   pkg/pkg.ml
   build
   --dev-pkg
   %{dev}%
   --with-uutf
   %{uutf:installed}%
   --with-cmdliner
   %{cmdliner:installed}%)))

((xdg 3.20.2)
 (((dune subst) :if dev)
  (rm -rf vendor/csexp)
  (rm -rf vendor/pp)
  (dune build -p (name) -j (jobs) @install (@doc :if with-doc))))
