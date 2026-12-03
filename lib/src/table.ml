open Acid
include Table_intf

let rec pp_ordering : 'a. 'a ordering Fmt.t =
 fun (type t) f (ordering : t ordering) ->
  let open Fmt in
  match ordering with
  | Ordering.Ascending -> string f "ASC"
  | Descending -> string f "DESC"
  | Nulls_first ordering -> pf f "%a NULLS FIRST" pp_ordering ordering
  | Nulls_last ordering -> pf f "%a NULLS LAST" pp_ordering ordering

let pp_referential_action f =
  let open Fmt in
  function
  | No_action -> string f "NO ACTION"
  | Restrict -> string f "RESTRICT"
  | Cascade -> string f "CASCADE"
  | Set_null -> string f "SET NULL"
  | Set_default -> string f "SET DEFAULT"

let pp_deferrability f =
  let open Fmt in
  function
  | Deferrable -> string f "DEFERRABLE"
  | Deferred_initially -> string f "DEFERRABLE INITIALLY DEFERRED"
  | Not_deferrable -> string f "NOT DEFERRABLE"

let referential_action_of_string = function
  | "NO ACTION" -> Some No_action
  | "RESTRICT" -> Some Restrict
  | "CASCADE" -> Some Cascade
  | "SET NULL" -> Some Set_null
  | "SET DEFAULT" -> Some Set_default
  | _ -> None

module Column = struct
  include Column

  let make_composite ?(foreign_keys = []) name type_ =
    { name; type_; foreign_keys }

  let make ?(foreign_keys = []) name type_ =
    make_composite ~foreign_keys name (Atomic type_)

  let make_nullable ?(foreign_keys = []) name type_ =
    make ~foreign_keys name (Nullable type_)

  module Foreign_key = struct
    include Foreign_key

    let make ?(deferrability = Not_deferrable) ?(on_delete = No_action)
        ?(on_update = No_action) reference =
      Reference { deferrability; reference; on_delete; on_update }

    let make_nullable ?(deferrability = Not_deferrable) ?(on_delete = No_action)
        ?(on_update = No_action) reference =
      Reference_opt { deferrability; reference; on_delete; on_update }
  end
end

let name (type tag) (module T : S' with type tag = tag) = T.Meta.name

module Meta (Minimal : sig
  val name : string

  type columns

  val columns : columns Column.List.t

  type primary

  val primary :
    (columns, 'tag) Expression.Column.List.t ->
    (primary, 'tag) Expression.Column.List.t
end) =
struct
  let schema = None
  let name = Minimal.name

  type columns = Minimal.columns

  let columns = Minimal.columns

  type mapped = columns Hlist.t

  let map v = v
  let unmap v = v
  let constraints _ = []

  type primary = Minimal.primary

  let primary = Minimal.primary

  type indexes = unit

  let indexes _ = Index.List.[]
end

module Schema = struct
  let rec unroll_column ({ name; type_ } : Schema.column) :
      Schema.column_atomic list =
    match type_ with
    | Type (Atomic t) -> [ { name; type_ = Type t } ]
    | Type (Composite { columns; _ }) ->
      let rec of_types : type t.
          t Column.Type.List.t -> Schema.column_atomic list = function
        | Column.Type.List.[] -> []
        | (field, t) :: tl ->
          { name = name ^ "_" ^ field; type_ = Type t } :: of_types tl
      in
      of_types columns
    | Type (Custom { repr; _ }) -> unroll_column { name; type_ = Type repr }
    | Type (Nullable t) ->
      unroll_column { name; type_ = Type t }
      |> List.map ~f:(function
        | ({ type_ = Type (Nullable _); _ } : Schema.column_atomic) as column ->
          column (* FIXME: Handle nullable through Custom *)
        | ({ type_ = Type t; _ } : Schema.column_atomic) as column ->
          { column with type_ = Type (Nullable t) })

  let of_table (type tag) (module T : S with type tag = tag) =
    let columns =
      let f Column.{ name; type_; _ } =
        Schema.{ name; type_ = Type type_ } |> unroll_column
      in
      Column.List.map ~f:{ f } T.Meta.columns
      |> List.concat
      |> Set.of_list (module Schema.Column_by_name)
    and constraints =
      let foreign =
        let f = function
          | Foreign_key { deferrability; reference; on_delete; on_update } ->
            let f = function
              | Foreign_reference { target; column } ->
                (column.name, target.column.name)
              | Foreign_reference_opt { target; column } ->
                (column.name, target.column.name)
            in
            let source, target =
              List_nonempty.to_list reference |> List.map ~f |> List.unzip
            and table =
              match List_nonempty.hd reference with
              | Foreign_reference { target = { table = (module T); _ }; _ }
              | Foreign_reference_opt { target = { table = (module T); _ }; _ }
                ->
                Schema.{ name = T.Meta.name; schema = T.Meta.schema }
            in
            Schema.Constraint.Foreign_key
              {
                deferrability;
                name =
                  Fmt.(
                    str "%s_%a_fkey" T.Meta.name
                      (list ~sep:(const char '_') string)
                      source);
                table;
                source;
                target;
                on_delete;
                on_update;
              }
        in
        List.map ~f T.constraints
      in
      let (Unique { expressions; _ }) = T.primary in
      match
        Index.Expression.List.map
          ~f:
            {
              f =
                (fun { Index.Expression.expression; _ } ->
                  match Expression.to_ast expression with
                  | Column { names; _ } -> names
                  | _ -> []);
            }
          expressions
        |> List.concat
      with
      | [] -> foreign
      | columns ->
        Schema.Constraint.Primary_key
          { name = Fmt.(str "%s_pkey" T.Meta.name); columns }
        :: foreign
    and indexes =
      let f : type kind tag. (kind, tag) Index.t -> _ =
        let of_expressions expressions =
          let f = function
            | { Index.Expression.expression; order } ->
              let rec index_order : 't. 't ordering -> Schema.Index.ordering =
               fun (type t) (ordering : t ordering) ->
                match ordering with
                | Ascending ->
                  { Schema.Index.ascending = true; nulls_first = None }
                | Descending -> { ascending = false; nulls_first = None }
                | Nulls_first order ->
                  { (index_order order) with nulls_first = Some true }
                | Nulls_last order ->
                  { (index_order order) with nulls_first = Some false }
              in
              (Expression.to_ast expression, index_order order)
          in
          Index.Expression.List.map ~f:{ f } expressions
          |> List_nonempty.of_list_exn
        in
        function
        | Index.Non_unique { expressions; name } ->
          {
            Schema.Index.expressions = of_expressions expressions;
            name = { name; schema = None };
            unique = false;
          }
        | Index.Unique { expressions; name } ->
          {
            expressions = of_expressions expressions;
            name = { name; schema = None };
            unique = true;
          }
      in
      Index.List.map ~f:{ f } T.indexes
    in
    Schema.
      {
        columns;
        constraints;
        indexes;
        name = { name = T.Meta.name; schema = T.Meta.schema };
      }

  include Schema

  module Constraint = struct
    include Constraint
    include Base.Comparable.Make (Constraint)
  end
end

let table_name (module Dialect : Dialect.S) = Dialect.table_name
