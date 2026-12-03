open Acid
open Table

type t =
  | Add_column of Schema.name * Schema.column_atomic
  | Add_constraint of Schema.name * Schema.Constraint.t
  | Alter_column_nullable of Schema.name * string * bool
  | Alter_column_type of
      Schema.name
      * string
      * Expression.Column.Type.any_atomic
      * Expression.Column.Type.any_atomic
  | Create_index of Schema.name * Schema.Index.t
  | Create_schema of string
  | Create_table of Schema.t
  | Drop_column of Schema.name * Schema.column_atomic
  | Drop_constraint of Schema.name * string
  | Drop_index of Schema.name
  | Drop_table of Schema.t

module Schema_ = struct
  let add_constraint table c = Add_constraint (table, c)
  let add_column table c = Add_column (table, c)

  let alter_column_nullable table c nullable =
    Alter_column_nullable (table, c, nullable)

  let alter_column_type table c from to_ =
    Alter_column_type (table, c, from, to_)

  let create (schema : Schema.t) =
    let indexes =
      List.map schema.indexes ~f:(fun index ->
          Create_index (schema.name, index))
    in
    Create_table schema :: indexes

  let create_index table index = [ Create_index (table, index) ]
  let drop schema = [ Drop_table schema ]
  let drop_constraint table name = [ Drop_constraint (table, name) ]
  let drop_column table column = [ Drop_column (table, column) ]
  let drop_index name = [ Drop_index name ]
end

let create t = Schema.of_table t |> Schema_.create
let create_schema name = Create_schema name
let drop t = Schema.of_table t |> Schema_.drop

let drop_column (table : (module S with type tag = 'tag))
    ({ name; type_; _ } : ('t, 'tag) Expression.Column.t) =
  let table = Schema.of_table table
  and columns : Schema.column_atomic list =
    Schema.unroll_column { name; type_ = Type type_ }
  in
  List.map columns ~f:(fun column -> Drop_column (table.name, column))

let pp_either l r f = function Either.First v -> l f v | Second v -> r f v

let pp_table_name dialect f Schema.{ name; schema } =
  Fmt.string f (table_name dialect ?schema name)

(* Indexes live in their table's schema, unless schemas are folded into
   names. *)
let index_name ((module Dialect : Dialect.S) as dialect) ?schema name =
  if Dialect.schemas then name else table_name dialect ?schema name

let pp_constraint dialect f =
  let open Fmt in
  function
  | Schema.Constraint.Primary_key { name; columns } ->
    pf f "@[<b 2>CONSTRAINT %s@ @[PRIMARY KEY (@[<h>%a@])@]@]" name
      (list ~sep:comma string) columns
  | Foreign_key
      { deferrability; name; table; source; target; on_delete; on_update } ->
    let deferrability =
      match deferrability with
      | Not_deferrable -> None
      | deferrability -> Some deferrability
    and on_delete =
      match on_delete with No_action -> None | action -> Some action
    and on_update =
      match on_update with No_action -> None | action -> Some action
    in
    pf f "@[<b 2>CONSTRAINT %s@ @[FOREIGN KEY (%a)@ REFERENCES %a(%a)%a%a%a@]@]"
      name
      (hvbox @@ list ~sep:comma string)
      source (pp_table_name dialect) table
      (hbox @@ list ~sep:comma string)
      target
      (hbox @@ option (sp ++ const string "ON DELETE " ++ pp_referential_action))
      on_delete
      (hbox @@ option (sp ++ const string "ON UPDATE " ++ pp_referential_action))
      on_update
      (hbox @@ option (sp ++ pp_deferrability))
      deferrability

let pp ((module Dialect : Dialect.S) as dialect) f =
  let open Fmt in
  function
  | Add_column (table, { name; type_ = Type type_ }) ->
    pf f "@[<h>ALTER TABLE %a@ @[ADD COLUMN %s@ %a@]@]" (pp_table_name dialect)
      table name Dialect.pp_type type_
  | Add_constraint (table, c) ->
    pf f "@[<h>ALTER TABLE %a ADD %a@]" (pp_table_name dialect) table
      (pp_constraint dialect) c
  | Alter_column_nullable (table, column, nullable) ->
    pf f "@[<h>ALTER TABLE %a ALTER COLUMN %s SET %s@]" (pp_table_name dialect)
      table column
      (if nullable then "NULL" else "NOT NULL")
  | Alter_column_type (table, column, Type from, Type to_) ->
    pf f "@[<h>ALTER TABLE %a ALTER COLUMN %s TYPE %s /* from %s */@]"
      (pp_table_name dialect) table column
      (Dialect.string_of_type ~include_nullable:false to_)
      (Dialect.string_of_type ~include_nullable:false from)
  | Create_index (table_name, { expressions; name = { name; schema }; unique })
    ->
    let rec pp_ordering f =
      let open Fmt in
      function
      | { Schema.Index.ascending = true; nulls_first = None } -> string f "ASC"
      | { Schema.Index.ascending = false; nulls_first = None } ->
        string f "DESC"
      | { ascending; nulls_first = Some nulls_first } as ordering
        when not Dialect.index_nulls_ordering ->
        if Bool.equal ascending nulls_first then
          pp_ordering f { ordering with nulls_first = None }
        else
          Fmt.failwith "index %s: NULLS %s is not supported in %s order" name
            (if nulls_first then "FIRST" else "LAST")
            (if ascending then "ascending" else "descending")
      | { nulls_first = Some true; _ } as ordering ->
        pf f "%a NULLS FIRST" pp_ordering { ordering with nulls_first = None }
      | { nulls_first = Some false; _ } as ordering ->
        pf f "%a NULLS LAST" pp_ordering { ordering with nulls_first = None }
    in
    pf f "@[<2>CREATE %sINDEX %s@ ON %a@ (%a)@]"
      (if unique then "UNIQUE " else "")
      (index_name dialect ?schema name)
      (pp_table_name dialect) table_name
      (box
      @@ list ~sep:comma (fun f (ast, ordering) ->
          let pp =
            match ast with
            | Expression.Column _ -> Dialect.(pp ~context:Index_definition)
            | _ ->
              Fmt.(
                const char '('
                ++ Dialect.(pp ~context:Index_definition)
                ++ const char ')')
          in
          Fmt.pf f "%a %a" pp ast pp_ordering ordering))
      (List_nonempty.to_list expressions)
  | Create_schema name ->
    if Dialect.schemas then pf f "@[<h>CREATE SCHEMA IF NOT EXISTS %S@]" name
  | Create_table { columns; constraints; name; _ } ->
    let columns =
      Set.to_list columns
      |> List.map
           ~f:(fun ({ name; type_ = Type type_ } : Schema.column_atomic) ->
             Either.First (Fmt.str "%s %a" name Dialect.pp_type type_))
    and constraints = List.map ~f:Either.second constraints in
    pf f "@[<hv 2>CREATE TABLE %a (@,%a)@]" (pp_table_name dialect) name
      (list ~sep:comma (box @@ pp_either string (pp_constraint dialect)))
      (columns @ constraints)
  | Drop_column (table, { name; _ }) ->
    pf f "@[<h>ALTER TABLE %a DROP COLUMN %s@]" (pp_table_name dialect) table
      name
  | Drop_constraint (table, name) ->
    pf f "@[<h>ALTER TABLE %a DROP CONSTRAINT %s@]" (pp_table_name dialect)
      table name
  | Drop_index name -> pf f "@[<h>DROP INDEX %a@]" (pp_table_name dialect) name
  | Drop_table { name; _ } ->
    pf f "@[<h> DROP TABLE %a@]" (pp_table_name dialect) name

module Schema = Schema_
