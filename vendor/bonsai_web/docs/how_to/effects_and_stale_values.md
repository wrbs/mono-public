# Effects and Stale Values

In [the Bonsai
Guide](/docs/guide/thinking_in_bonsai.md#when-should-i-use-bonsaistate-or-bonsaistate)
we showed how closing over a data structure in an effect can introduce a
data race. Let's go over a similar example of how effects can read stale
data.

In the example below, we have a counter and a derived value,
`doubled = count * 2`. The button increments the counter and then logs
the doubled value observed by the effect.

**Exercise:** Click on the button. What do you see in the log? Why?

``` ocaml
let closed_over_value ~log ~log_string (graph @ local) =
  let count, set_count = Bonsai.state' 0 graph in
  let doubled =
    let%arr count in
    count * 2
  in
  let increment_and_log =
    let%arr doubled and set_count and log in
    fun () ->
      let%bind.Effect () = set_count (fun count -> count + 1) in
      log [%string "doubled = %{doubled#Int}"]
  in
  let%arr count and doubled and log_string and increment_and_log in
  Example_view.view
    ~count
    ~doubled
    ~log_string
    ~on_click:(increment_and_log ())
;;
```

You should notice that after clicking on the button, `Count` and
`Current doubled value` update, but the log contains the *previous*
doubled value. The effect is using the `doubled` value that was current
when the button was clicked, before the call to `set_count` took effect.

Instead, we can use `Bonsai.peek` to read the current value of a
`Bonsai.t` *after* other effects have run.

``` ocaml
val peek
  :  here:[%call_pos]
  -> 'a Bonsai.t
  -> local_ Bonsai.graph
  -> 'a Computation_status.t Effect.t Bonsai.t
```

``` ocaml
let peek_after_state_change ~log ~log_string (graph @ local) =
  let count, set_count = Bonsai.state' 0 graph in
  let doubled =
    let%arr count in
    count * 2
  in
  let peek_doubled = Bonsai.peek doubled graph in
  let increment_and_log =
    let%arr peek_doubled and set_count and log in
    fun () ->
      let%bind.Effect () = set_count (fun count -> count + 1) in
      match%bind.Effect peek_doubled with
      | Active doubled -> log [%string "doubled = %{doubled#Int}"]
      | Inactive -> Effect.Ignore
  in
  let%arr count and doubled and log_string and increment_and_log in
  Example_view.view
    ~count
    ~doubled
    ~log_string
    ~on_click:(increment_and_log ())
;;
```

With `Bonsai.peek`, the effect logs the doubled value after the counter
update has taken effect.

If the `peek` backing an effect is in an [inactive code
branch](/docs/guide/bonsais_lifecycle.md#what-are-lifecycle-events), it
will be unable to retrieve a fresh value, so it returns values wrapped
in a `Computation_status.t`, just like [`state_machine_with_input`'s
`input`](/docs/quick_start.md#state).

