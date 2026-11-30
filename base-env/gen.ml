open! Core

let same_name_tools =
  [ "ocamlformat-rpc"
  ; "patdiff-git-wrapper"
  ; "ocamllsp"
  ; "menhir"
  ; "ocp-indent"
  ; "ocp-indent-gen-rules"
  ; "ocamlformat"
  ; "patdiff"
  ; "sexp"
  ]
;;

let renamed_tools = [ "csv", "janestreet_csv" ]

(* not linked into the switch, whose own dune (from opam) bootstraps this one *)
let unlinked_tools = [ "dune" ]

module Repo_entry = struct
  type data = { full_repo : string } [@@sexp.allow_extra_fields] [@@deriving sexp]
  type t = string * data [@@deriving of_sexp]
end

(* [packages.sexp] nests package entries as [(name version)] or [(name version dir)] *)
let rec find_package_version (sexp : Sexp.t) ~name =
  match sexp with
  | Atom _ -> None
  | List (Atom name' :: Atom version :: _) when String.equal name name' -> Some version
  | List sexps -> List.find_map sexps ~f:(find_package_version ~name)
;;

let switch_template ~repo_arg ~compiler_version ~dune_version =
  [%string
    {|#!/bin/bash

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
	--packages oxcaml-compiler.%{compiler_version} \
	--repos %{repo_arg} \
	--no-install
eval $(opam env --switch .)

# optimized dune
OCAMLPARAM="_,O3=1" opam install -y dune.%{dune_version}
opam install -y ocamlfind
|}]
;;

let make_switch =
  Command.basic ~summary:"generate the bash script"
  @@
  let%map_open.Command sexp_path = anon ("REPOS_SEXP_PATH" %: string)
  and packages_sexp_path = anon ("PACKAGES_SEXP_PATH" %: string) in
  fun () ->
    let repos = Sexp.load_sexps_conv_exn sexp_path [%of_sexp: Repo_entry.t] in
    let packages = Sexp.load_sexps packages_sexp_path in
    let version name =
      List.find_map packages ~f:(find_package_version ~name)
      |> Option.value_exn ~message:[%string "%{name} not found in packages.sexp"]
    in
    let compiler_version = version "oxcaml-compiler" in
    let dune_version = version "dune" in
    let repo_arg =
      [ "ox"; "opam" ]
      |> List.map ~f:(fun name ->
        List.find_map_exn repos ~f:(fun (repo, { full_repo }) ->
          let%map.Option () = Option.some_if ([%equal: string] repo name) () in
          let hash = String.rsplit2_exn full_repo ~on:'#' |> Tuple2.get2 in
          let short_hash = String.prefix hash 10 in
          [%string "%{name}-%{short_hash}=%{full_repo}"]))
      |> String.concat ~sep:","
    in
    print_string (switch_template ~repo_arg ~compiler_version ~dune_version)
;;

let install_tools_template ~install_commands ~ensure_link_commands =
  [%string
    {|#!/bin/bash

set -euo pipefail

cd "$(dirname "$0")"
cd ..

eval $(opam env --switch . --set-switch)

context="${CONTEXT:-opt}"

# the build would wait on the watcher's lock without saying so
if tmux has-session -t =mono-build 2>/dev/null; then
	echo "the mono-build watcher is running: stop it first (tmux kill-session -t mono-build)"
	exit 1
fi

set -x
dune build @_build/$context/tooling

mkdir -p _tools
%{install_commands}
set +x 

ensure_link() {
  local link="$1" target="$2"
  echo "linking $link -> $target"
  local abs_target
  abs_target="$(realpath "$target")"
  if [ ! -e "$link" ] && [ ! -L "$link" ]; then
    ln -s "$abs_target" "$link"
  elif [ -L "$link" ] && [ "$(readlink "$link")" = "$abs_target" ]; then
    return 0
  else
    echo "Error: '$link' exists but is not a symlink to '$abs_target'" >&2
    return 1
  fi
}

%{ensure_link_commands}
|}]
;;

let tools = renamed_tools @ List.map same_name_tools ~f:(fun n -> n, n)

let install_tools =
  Command.basic ~summary:"generate the bash script"
  @@
  let%map_open.Command () = return () in
  fun () ->
    let install_commands =
      List.map
        (tools @ List.map unlinked_tools ~f:(fun n -> n, n))
        ~f:(fun (target_name, built_name) ->
          [%string
            "install -m 755 _build/install/${context}/bin/%{built_name} \
             _tools/%{target_name}"])
      |> String.concat_lines
    in
    let ensure_link_commands =
      List.map tools ~f:(fun (bin, _) ->
        [%string "ensure_link _opam/bin/%{bin} _tools/%{bin}"])
      |> String.concat_lines
    in
    print_string (install_tools_template ~install_commands ~ensure_link_commands)
;;

let command =
  Command.group
    ~summary:"gen builder"
    [ "make-switch", make_switch; "install-tools", install_tools ]
;;

let () = Command_unix.run command
