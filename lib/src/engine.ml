open Acid_lwt

type error =
  [ `Foreign_key_violation
  | `Not_null_violation
  | `Sqml_deadlock
  | `Sqml_engine of string
  | `Unique_violation of string
  ]
[@@deriving eq]

let pp_error fmt = function
  | `Foreign_key_violation -> Fmt.string fmt "SQL foreign key violation"
  | `Not_null_violation -> Fmt.string fmt "SQL not null violation"
  | `Sqml_deadlock -> Fmt.string fmt "SQL deadlock detected"
  | `Sqml_engine error -> Fmt.pf fmt "SQL engine error: %s" error
  | `Unique_violation msg -> Fmt.pf fmt "SQL unique violation: %s" msg

let error_to_string e = Fmt.to_to_string pp_error e

module type S = sig
  type t
  type transaction

  module Model : Model.S

  val query :
    transaction ->
    ?tags:Logs.Tag.set ->
    ('t, 'arity) Model.Query.t ->
    ( ('t, 'arity, ([> error ] as 'error)) Root.Model.result,
      'error )
    Lwt_result.t

  type ('args, 'tag, 'res, 'arity) prepared

  val pp_prepared : _ prepared Fmt.t
  val dialect : t -> (module Dialect.S)

  val prepare :
    'args Expression.Type.List.t ->
    (('args, 'tag) Expression.List.t -> ('res, 'arity) Model.Query.t) ->
    ('args, 'tag, 'res, 'arity) prepared

  val run :
    ('args, 'tag, 'res, 'arity) prepared ->
    transaction ->
    ?tags:Logs.Tag.set ->
    'args Hlist.t ->
    ( ('res, 'arity, ([> error ] as 'error)) Root.Model.result,
      'error )
    Lwt_result.t

  val connect :
    t ->
    ?tags:Logs.Tag.set ->
    (transaction -> ('res, 'error) Lwt_result.t) ->
    ('res, ([> error ] as 'error)) Lwt_result.t

  val with_savepoint :
    pp_error:'error Fmt.t ->
    transaction ->
    ?tags:Logs.Tag.set ->
    (transaction -> ('res, ([> error ] as 'error)) Lwt_result.t) ->
    ('res, 'error) Lwt_result.t

  (** [execute_ddl transaction statement] runs the schema definition
      [statement]. *)
  val execute_ddl :
    transaction ->
    ?tags:Logs.Tag.set ->
    Table.Query.t ->
    (unit, [> error ]) Lwt_result.t

  val close : t -> unit Lwt.t
  val schema : t -> (Table.Schema.t list, [> error ]) Lwt_result.t
end

let fail fmt = Fmt.kstr (fun s -> Lwt_result.fail (`Sqml_engine s)) fmt

(** [version (module E) transaction] is the version of the model held by the
    database. *)
let version (type transaction)
    (module E : S with type transaction = transaction)
    (transaction : transaction) : (Semver.t, error) Result.t Lwt.t =
  let open Let.Syntax (Lwt) in
  E.with_savepoint ~pp_error transaction (fun transaction ->
      E.query transaction E.Model.Versioning.current)
  >>| function
  | Result.Ok (Model.One_maybe (Some current)) -> Result.Ok current
  | Result.Ok (Model.One_maybe None) ->
    Result.Error (`Sqml_engine "no model version recorded")
  | Result.Error _ as error -> error

let validate (module E : S) current =
  if Semver.equal current E.Model.version then Lwt_result.return ()
  else
    fail "model version mismatch: code at %s, data at %s"
      (Semver.to_string E.Model.version)
      (Semver.to_string current)

let check (type t) (module E : S with type t = t) (t : t) =
  E.connect t @@ fun transaction ->
  let open Let.Syntax (Lwt) in
  version (module E) transaction >>= function
  | Result.Ok current -> validate (module E) current
  | Result.Error error ->
    fail "model not initialized (expected version %s): %a"
      (Semver.to_string E.Model.version)
      pp_error error

let migrate (type t transaction)
    ?(post_creation = fun (_ : transaction) -> Lwt_result.return ())
    (module E : S with type t = t and type transaction = transaction) (t : t) =
  let open Let.Syntax (Lwt) in
  let create transaction =
    Logs.with_info (fun m ->
        m "create model at version %s" (Semver.to_string E.Model.version))
    @@ fun () ->
    let*! () =
      let statements =
        let (module Metadata : Table.S with type tag = E.Model.tag) =
          E.Model.metadata
        in
        List.map ~f:Table.Query.create_schema
          (Option.to_list Metadata.Meta.schema)
        @ Table.Query.create (module Metadata)
        @ Model.create (module E.Model)
      in
      let rec execute = function
        | [] -> Lwt_result.return ()
        | statement :: statements ->
          let*! () = E.execute_ddl transaction statement in
          execute statements
      in
      execute statements
    in
    let*! () = post_creation transaction in
    let+! Model.Zero = E.query transaction E.Model.Versioning.record in
    ()
  in
  let attempt () : ((unit, error) Result.t, error) Lwt_result.t =
    E.connect t @@ fun transaction ->
    version (module E) transaction >>= function
    | Result.Ok current ->
      let+ result = validate (module E) current in
      Result.Ok result
    | Result.Error error ->
      let* () = Logs.debug (fun m -> m "no model found: %a" pp_error error) in
      let+! () = create transaction in
      Result.Ok ()
  in
  (* Processes starting together on an empty database race to create the model:
     the losers fail, and find it created when trying again. *)
  (attempt () >>= function
   | Result.Ok result -> Lwt.return result
   | Result.Error error -> (
     let* () =
       Logs.warn (fun m ->
           m "model initialization failed, retrying: %a" pp_error error)
     in
     let+ result = attempt () in
     match result with
     | Result.Ok result -> result
     | Result.Error error -> Result.Error error)
    : (unit, error) Lwt_result.t
    :> (unit, [> error ]) Lwt_result.t)

let diff (type t) (module E : S with type t = t) (t : t) =
  let open Let.Syntax2 (Lwt_result) in
  let+ meta = E.schema t in
  Model.diff (E.dialect t) (module E.Model) meta
