(** The SQL that differs between the databases guardian supports, by
    {!type:Veins.Dialect.kind}. The backend's requests render it for the dialect
    of the connection they run on (see {!Veins.Dialect.request}), so one
    backend serves MariaDB and PostgreSQL (15+). *)

type kind = Veins.Dialect.kind =
  | Mariadb
  | Postgresql

(** [uuid_select kind field] selects the UUID stored in [field] as a lowercase
    dashed string. *)
val uuid_select : kind -> string -> string

(** [uuid_value kind placeholder] turns a dashed UUID parameter into the
    stored representation. *)
val uuid_value : kind -> string -> string

(** [null_safe_equal kind left right] compares [left] and [right] so that two
    [NULL]s are equal. On PostgreSQL the parameter takes its type from the
    other side, so it also works for a placeholder that may be [NULL]. *)
val null_safe_equal : kind -> string -> string -> string

(** [restore_on_conflict kind columns] ends an [INSERT … VALUES (…)] so that a
    row conflicting on the unique [columns] (comma separated) is restored:
    [mark_as_deleted = NULL], [updated_at = NOW()]. *)
val restore_on_conflict : kind -> string -> string

(** [(key, date, sql)] of every schema migration, oldest first. *)
val migrations : kind -> (string * string * string) list

(** All of guardian's tables. *)
val tables : kind -> string list
