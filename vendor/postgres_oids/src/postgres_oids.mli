(** OIDs of commonly-used built-in PostgreSQL types, as assigned in the [pg_type] system
    catalog ([src/include/catalog/pg_type.dat] in the PostgreSQL sources). OIDs of
    built-in types are stable across PostgreSQL versions.

    This list is hand-maintained and not exhaustive; add entries as needed. A test in
    postgres_async's test suite verifies every entry against a live server's [pg_type]
    catalog. *)

val bool : int
val bytea : int
val char : int
val name : int
val int8 : int
val int2 : int
val int4 : int
val text : int
val oid : int
val json : int
val float4 : int
val float8 : int
val bpchar : int
val varchar : int
val date : int
val time : int
val timestamp : int
val timestamptz : int
val interval : int
val numeric : int
val uuid : int
val jsonb : int

(** All of the above, keyed by [pg_type.typname]. *)
val all_by_typname : (string * int) list
