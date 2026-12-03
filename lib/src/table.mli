include module type of Table_intf

val pp_ordering : _ ordering Fmt.t
val pp_referential_action : referential_action Fmt.t
val pp_deferrability : deferrability Fmt.t
val referential_action_of_string : string -> referential_action option
val name : (module S' with type tag = _) -> string

(** [table_name dialect ?schema name] is the quoted name of table [name] in
    [schema], mangled into a single name if [dialect] has no schemas. *)
val table_name : Dialect.t -> ?schema:string -> string -> string

module Column : sig
  include module type of Column

  val make :
    ?foreign_keys:'a Foreign_key.t list -> string -> 'a Type.atomic -> 'a t

  val make_nullable :
    ?foreign_keys:'a option Foreign_key.t list ->
    string ->
    'a Type.atomic ->
    'a option t

  val make_composite :
    ?foreign_keys:'a Foreign_key.t list -> string -> 'a Type.t -> 'a t

  module Foreign_key : sig
    include module type of Foreign_key

    val make :
      ?deferrability:deferrability ->
      ?on_delete:referential_action ->
      ?on_update:referential_action ->
      ('a, 'b) reference ->
      'a t

    val make_nullable :
      ?deferrability:deferrability ->
      ?on_delete:referential_action ->
      ?on_update:referential_action ->
      ('a, 'b) reference ->
      'a option t
  end
end

module Meta (Minimal : sig
  val name : string

  type columns

  val columns : columns Column.List.t

  type primary

  val primary :
    (columns, 'tag) Expression.Column.List.t ->
    (primary, 'tag) Expression.Column.List.t
end) :
  META with type columns = Minimal.columns and type primary = Minimal.primary

module Schema : sig
  include module type of Schema

  module Constraint : sig
    include module type of Constraint
    include Base.Comparable.S with type t := t
  end

  val unroll_column : column -> column_atomic list
  val equal_column : column -> column -> bool
  val of_table : (module S with type tag = 'tag) -> t
end
