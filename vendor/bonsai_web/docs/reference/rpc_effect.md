# Rpc_effect

`Rpc_effect` is a library for interacting with RPCs in `Bonsai` using
`Effect.t`s.

## Dispatch a single request

Use `Rpc_effect.Rpc.dispatcher` to send a single request to an RPC
endpoint.

``` ocaml
module Echo_dispatcher = struct
  let component
    ~(query : string Bonsai.t)
    ~(set_response : (string -> unit Effect.t) Bonsai.t)
    (graph @ local)
    =
    let dispatch_echo = Rpc_effect.Rpc.dispatcher Echo.rpc graph in
    let%arr query and dispatch_echo and set_response in
    let on_click =
      match%bind.Effect dispatch_echo query with
      | Ok (echo_response : string) -> set_response echo_response
      | Error error ->
        Effect.of_sync_fun eprint_s [%sexp (error : Error.t)]
    in
    {%html|
     <Skyline_button_v2.view
       ~type_attr:%{Submit}
       ~intent:%{`Primary}
       ~disabled:%{String.is_empty query}
       ~on_click
       ~size:%{`Md}
     >
       #{" Send Echo Request "}
     </>
    |}
  ;;
end
```

## Polling an RPC

`Rpc_effect` provides functions for polling an RPC endpoint. For regular
RPC endpoints, use `Rpc_effect.Rpc.poll`. Many web apps use
[`Polling_state_rpc`](https://github.com/janestreet/polling_state_rpc),
which has some web app specific optimizations. `Rpc_effect` provides a
`Rpc_effect.Polling_state_rpc.poll` function for those apps.

### `Output_type`

When polling, there are many options for what data about the polling RPC
is returned. You can control this by passing in different variants of
`Output_type`.

Let's demonstrate how `Output_type` changes the data returned. This
example uses an RPC that echoes back the query after a short delay. Two
pollers are created with different output types:

-   `Pending_or_error`: Returns the current poll state for the most
    recent query
-   `Response_state`: Returns the most recent result, regardless if it's
    for an old query.

> **Exercise**: Suppose you edit the query. What would the outputs from
> `Pending_or_error` and `Response_state` be? Why would they be
> different?

``` ocaml
module Echo_output_types = struct
  let poll ~query (graph @ local) =
    let (pending_or_error_result
          : string Rpc_effect.Poll_result.Pending_or_error.t Bonsai.t)
      =
      Rpc_effect.Polling_state_rpc.poll
        ~equal_query:[%equal: string]
        Echo.polling_rpc
        query
        ~every:(Bonsai.return (Time_ns.Span.of_sec 0.5))
        ~output_type:Pending_or_error
        graph
    in
    let (response_state_result
          : string Rpc_effect.Poll_result.Response_state.t Bonsai.t)
      =
      Rpc_effect.Polling_state_rpc.poll
        ~equal_query:[%equal: string]
        Echo.polling_rpc
        query
        ~every:(Bonsai.return (Time_ns.Span.of_sec 0.5))
        ~output_type:Response_state
        graph
    in
    Bonsai.both pending_or_error_result response_state_result
  ;;
end
```

**Answer**: Editing the query causes `Pending_or_error` to change to
`Pending` immediately because it returns the status for the **latest
query**, while `Response_state` stays the same because it returns the
**most recent result**, even if the query is out of date.

Once the RPC resolves, both `Response_state` and `Pending_or_error` show
the query echoed back, because the status for the latest query and the
most recent result are now the same.

### Getting metadata

Some output types only return metadata, such as the last query, or the
current status of the in-flight request.

``` ocaml
module Echo_combined_output = struct
  let poll ~(query : string Bonsai.t) (graph @ local)
    : string option Bonsai.t
    =
    Rpc_effect.Polling_state_rpc.poll
      ~equal_query:[%equal: string]
      Echo.polling_rpc
      query
      ~every:(Bonsai.return (Time_ns.Span.of_sec 1.))
      ~output_type:Last_query
      graph
  ;;
end
```

### Combining output types

You can combine multiple output types using list syntax, e.g.
`[Pending_or_error; Last_query]`. This will make `poll` return a
[`Heterogeneous_list`](https://github.com/janestreet/heterogeneous_list/tree/oxcaml)
of each entry's response type.

``` ocaml
module Echo_combined_output = struct
  let poll ~(query : string Bonsai.t) (graph @ local) =
    Rpc_effect.Polling_state_rpc.poll
      ~equal_query:[%equal: string]
      Echo.polling_rpc
      query
      ~every:(Bonsai.return (Time_ns.Span.of_sec 0.5))
      ~output_type:[ Pending_or_error; Last_query ]
      graph
  ;;
end
```

### Handling RPC response errors

The polling functions have built in logic for handling errors in the RPC
*connection*. For instance, `Pending_or_error` will return the `Error`
variant if your Bonsai app fails to connect to the RPC server. However,
`Pending_or_error` will **not** return the `Error` variant if your
Bonsai app successfully connects to the RPC server and the server
returns an error value. Instead, it will return `Ok (Error 'error')`,
since the RPC connection succeeded.

To get `Pending_or_error` to return an `Error` when your RPC server
returns an error value, you can use the `Join_or_error` combinator to
combine both the RPC connection errors and the RPC response errors.

Note that this only works if the RPC itself returns an `Or_error.t`.
Otherwise there's no second `Or_error` to flatten.

``` ocaml
module Validate_join_or_error = struct
  let poll ~query (graph @ local) =
    let response_state_result =
      Rpc_effect.Polling_state_rpc.poll
        ~equal_query:[%equal: int]
        Validate.rpc
        query
        ~every:(Bonsai.return (Time_ns.Span.of_sec 0.5))
        ~output_type:Response_state
        graph
    in
    let join_or_error_result =
      Rpc_effect.Polling_state_rpc.poll
        ~equal_query:[%equal: int]
        Validate.rpc
        query
        ~every:(Bonsai.return (Time_ns.Span.of_sec 0.5))
        ~output_type:(Join_or_error Response_state)
        graph
    in
    Bonsai.both response_state_result join_or_error_result
  ;;
end
```

### All `Output_type` variants

#### Reasonably full representations

These are the representations that return the entire RPC response, plus
some other data

##### **`Abstract`**

-   Response type: `('query, 'response) Poll_result.t`
-   Description: An abstract poll result to pass into another function.
    You can call `Poll_result.get_output` on it to get relevant data.
-   Example: N/A

##### **`Pending_or_error`**

-   Response type: `'response Pending_or_error.t`
-   Description: The poll result state for the most recent query
-   Example: `Pending`

##### **`Response_state`**

-   Response type: `'response Response_state.t`
-   Description: The most recent response, even if it's for an old query
-   Example: `Ok "foo"`

##### **`Response_state_with_details`**

-   Response type: `('query, 'response) Response_state_with_details.t`
-   Description: `Response_state` with additional information about the
    query and timestamps
-   Example: `Ok { response = "foo"; got_response_at = …; query = 1 }`

##### **`Legacy_record`**

-   Response type: `('query, 'response) Legacy_record.t`
-   Description: The old API representation. Useful for calling old
    helper functions.
-   Example:
    `{ last_ok_response = Some (1, "foo"); last_error = None; inflight_query = Some 2; refresh = … }`

##### **`Raw_representation`**

-   Response type: `('query, 'response) Raw_representation.t`
-   Description: The underlying representation of `Poll_result.t`
-   Example:
    `{ last_ok_response = Some (1, "foo", …); last_error = None; inflight_query = Some (2, …); refresh = … ; equal_query = … }`

#### Metadata and parts

These return specific parts of responses, for instance metadata

##### **`Fetching_status`**

-   Response type: `'query Fetching_status.t`
-   Description: Information about the inflight query
-   Example:
    `Fetching { query = 2; query_changed = true; query_changed_since_last_ok = true }`

##### **`Fetching_status_with_details`**

-   Response type: `('query * Time_ns.t) Fetching_status.t`
-   Description: `Fetching_status` plus a timestamp for when the query
    was sent
-   Example:
    `Fetching { query = (2, …); query_changed = true; query_changed_since_last_ok = true }`

##### **`Last_ok_response`**

-   Response type: `'response option`
-   Description: The latest good response. Nothing about errors, queries
    changing, etc.
-   Example: `Some "foo"`

##### **`Last_ok_response_with_details`**

-   Response type: `('query * 'response * Time_ns.t) option`
-   Description: `Last_ok_response` with additional information about
    the query and timestamps
-   Example: `Some (1, "foo", …)`

##### **`Error`**

-   Response type: `Error.t option`
-   Description: Errors handled independently from responses (as opposed
    to, say, Response_state)
-   Example: `None`

##### **`Error_with_details`**

-   Response type: `('query * Error.t * Time_ns.t) option`
-   Description: As above, with additional information about the query
    and timestamps
-   Example: `None`

##### **`Last_query`**

-   Response type: `'query option`
-   Description: The latest query that has received a response
-   Example: `Some 1`

##### **`Refresh_effect`**

-   Response type: `unit Effect.t`
-   Description: Manual repoll functionality
-   Example: N/A

#### Combinators

These are used with existing output types.

##### **`Join_or_error`**

-   Response type: The output type of its argument, with
    `'response Or_error.t` replaced with `'response`
-   Description: Flattens RPC connection errors and response errors into
    a single error type. (This can only be used when your RPC's response
    type is an Or_error.)
-   Example: If Response_state gives you the response `Ok (Ok "bar")`.
    Then, Join_or_error Response_state gives you the response
    `Ok "bar"`.

##### **`[Pending_or_error; Last_ok_response]`**

-   Response type: A heterogeneous list of the respective response types
-   Description: Combines multiple output types
-   Example: `[ Pending ; Some "foo"]`

