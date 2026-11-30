let am_running_test =
  match Sys.getenv_opt "TESTING_FRAMEWORK" with
  | Some _ -> true
  | None -> false
;;
