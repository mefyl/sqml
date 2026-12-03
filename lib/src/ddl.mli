(** Schema definition statements. *)

open Table

type t

val create : (module S with type tag = 'tag) -> t list
val create_schema : string -> t
val drop : (module S with type tag = 'tag) -> t list

val drop_column :
  (module S with type tag = 'tag) -> (_, 'tag) Expression.Column.t -> t list

val pp : Dialect.t -> t Fmt.t

module Schema : sig
  val add_column : Schema.name -> Schema.column_atomic -> t
  val add_constraint : Schema.name -> Schema.Constraint.t -> t
  val alter_column_nullable : Schema.name -> string -> bool -> t

  val alter_column_type :
    Schema.name ->
    string ->
    Expression.Column.Type.any_atomic ->
    Expression.Column.Type.any_atomic ->
    t

  val create : Schema.t -> t list
  val create_index : Schema.name -> Schema.Index.t -> t list
  val drop : Schema.t -> t list
  val drop_column : Schema.name -> Schema.column_atomic -> t list
  val drop_constraint : Schema.name -> string -> t list
  val drop_index : Schema.name -> t list
end
