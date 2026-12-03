open Utils

type many = Many
type one = One
type one_maybe = One_or_zero
type zero = Zero

type _ arity =
  | Many : many arity
  | One : one arity
  | One_maybe : one_maybe arity
  | Zero : zero arity

type ('t, 'arity, 'error) result =
  | Many : ('t, 'error) Sequence.t -> ('t, many, 'error) result
  | One : 't -> ('t, one, 'error) result
  | One_maybe : 't option -> ('t, one_maybe, 'error) result
  | Zero : ('t, zero, 'error) result

type 'tag excluded = {
  excluded : 't. ('t, 'tag) Expression.t -> ('t, 'tag) Expression.t;
}

type ('from, 'to_) mapper = {
  map : 't. ('t, 'from) Expression.t -> ('t, 'to_) Expression.t;
}

type ('arity, 'tag) on_conflict =
  | Fail : (one, _) on_conflict
  | Ignore : (one_maybe, _) on_conflict
  | Set :
      ('tag excluded -> 'tag Expression.assignment list)
      -> (one, 'tag) on_conflict
  | Update : (one, _) on_conflict

module type GROUP = sig
  type group
  type tag
  type aggregated
end

module Order_by = struct
  type 'tag t =
    | ( :: ) :
        (('t, 'tag) Expression.t * 't Table_intf.ordering) * 'tag t
        -> 'tag t
    | [] : _ t
end

module type S = sig
  val version : Semver.t

  type tag

  val tables : unit -> (module Table.S with type tag = tag) array

  (** The table where engines keep track of the model. *)
  val metadata : (module Table.S with type tag = tag)

  module BindTable (Meta : Table.META) :
    Table.S with type model = tag and module Meta = Meta

  module type JOIN = sig
    include Selectable.S
    module L : Selectable.S with type model = model
    module R : Selectable.S with type model = model

    val selected_left : L.tag Selected.t -> tag Selected.t
    val selected_right : R.tag Selected.t -> tag Selected.t
  end

  module type INNER_JOIN = sig
    include JOIN

    val left : ('t, L.tag) Expression.t -> ('t, tag) Expression.t
    val right : ('t, R.tag) Expression.t -> ('t, tag) Expression.t
  end

  module type LEFT_OUTER_JOIN = sig
    include JOIN

    val left : ('t, L.tag) Expression.t -> ('t, tag) Expression.t
    val right : ('t, R.tag) Expression.t -> ('t Option.t, tag) Expression.t
  end

  module type RIGHT_OUTER_JOIN = sig
    include JOIN

    val left : ('t, L.tag) Expression.t -> ('t Option.t, tag) Expression.t
    val right : ('t, R.tag) Expression.t -> ('t, tag) Expression.t
  end

  module type OUTER_JOIN = sig
    include JOIN

    val left : ('t, L.tag) Expression.t -> ('t Option.t, tag) Expression.t
    val right : ('t, R.tag) Expression.t -> ('t Option.t, tag) Expression.t
  end

  module Join
      (L : Selectable.S with type model = tag)
      (R : Selectable.S with type model = tag) : sig
    module type INNER =
      INNER_JOIN with type model = tag and module L = L and module R = R

    module type OUTER =
      OUTER_JOIN with type model = tag and module L = L and module R = R

    module type LEFT_OUTER =
      LEFT_OUTER_JOIN with type model = tag and module L = L and module R = R

    module type RIGHT_OUTER =
      RIGHT_OUTER_JOIN with type model = tag and module L = L and module R = R

    include INNER

    val on : (bool, tag) Expression.t -> (module INNER)
    val outer_on : (bool, tag) Expression.t -> (module OUTER)
    val left_on : (bool, tag) Expression.t -> (module LEFT_OUTER)
    val right_on : (bool, tag) Expression.t -> (module RIGHT_OUTER)
  end

  module Query : sig
    type ('t, 'tag) delete = {
      from : (module Table.S with type model = tag and type tag = 'tag);
      where : (bool, 'tag) Expression.t option;
      returning : ('t, 'tag) Expression.t;
    }

    type 't select =
      | Select : {
          for' : Expression.for' option;
          from :
            (module Selectable.S with type model = tag and type tag = 'tag);
          group_by : (_, 'tag) Expression.t option;
          limit : int option;
          order_by : 'tag Order_by.t;
          skip_locked : bool;
          what : ('t, _) Expression.t;
          where : (bool, 'tag) Expression.t option;
        }
          -> 't select

    type ('t, 'tag, 'from) update = {
      into : (module Table.S with type model = tag and type tag = 'tag);
      from :
        (module Selectable.S with type model = tag and type tag = 'from) option;
      what : 'tag Expression.assignment list;
      where : (bool, 'tag) Expression.t option;
      returning : ('t, 'tag) Expression.t;
    }

    type ('t, 'arity) t = private
      | Delete : {
          from : (module Table.S with type model = tag and type tag = 'tag);
          where : (bool, 'tag) Expression.t option;
        }
          -> (unit, zero) t
      | Delete_returning : ('t, 'tag) delete -> ('t, many) t
      | Delete_unique : ('t, 'tag) delete -> ('t, one_maybe) t
      | Insert : {
          excluded : 't. ('t, 'tag) Expression.t -> ('t, 'tag) Expression.t;
          into :
            (module Table.S
               with type model = tag
                and type Meta.mapped = 'mapped
                and type tag = 'tag);
          on_conflict : (_, 'tag) on_conflict;
          on_conflict_index : (_ Table.Index.unique, 'tag) Table.Index.t option;
          value : ('mapped, 'free) Expression.t;
        }
          -> (unit, zero) t
      | Insert_returning : {
          excluded : 't. ('t, 'tag) Expression.t -> ('t, 'tag) Expression.t;
          into :
            (module Table.S
               with type model = tag
                and type Meta.mapped = 'mapped
                and type tag = 'tag);
          on_conflict : ('arity, 'tag) on_conflict;
          on_conflict_index : (_ Table.Index.unique, 'tag) Table.Index.t option;
          returning : ('t, 'tag) Expression.t;
          value : ('mapped, 'free) Expression.t;
        }
          -> ('t, 'arity) t
      | Select : 't select -> ('t, many) t
      | Select_unique : 't select -> ('t, one_maybe) t
      | Update : {
          into : (module Table.S with type model = tag and type tag = 'tag);
          what : 'tag Expression.assignment list;
          where : (bool, 'tag) Expression.t option;
        }
          -> (unit, zero) t
      | Update_returning : ('t, 'tag, 'from) update -> ('t, many) t
      | Update_unique : ('t, 'tag, 'from) update -> ('t, one_maybe) t

    val arity : (_, 'arity) t -> 'arity arity
  end

  val delete :
    from:(module Table.S with type model = tag and type tag = 'tag) ->
    ?where:(bool, 'tag) Expression.t ->
    unit ->
    (unit, zero) Query.t

  val delete_unique :
    from:(module Table.S with type model = tag and type tag = 'tag) ->
    ('indexed Table.Index.unique, 'tag) Table.Index.t ->
    ('indexed, 'tag) Expression.List.t ->
    ?where:(bool, 'tag) Expression.t ->
    ('res, 'tag) Expression.t ->
    ('res, one_maybe) Query.t

  val delete_returning :
    from:(module Table.S with type model = tag and type tag = 'tag) ->
    ?where:(bool, 'tag) Expression.t ->
    ('res, 'tag) Expression.t ->
    ('res, many) Query.t

  val insert :
    into:
      (module Table.S
         with type model = tag
          and type Meta.mapped = 'mapped
          and type tag = 'tag) ->
    ?on_conflict:(_, 'tag) on_conflict ->
    ?on_conflict_index:(_ Table.Index.unique, 'tag) Table.Index.t ->
    ('mapped, 'free) Expression.t ->
    (unit, zero) Query.t

  val insert_returning :
    into:
      (module Table.S
         with type model = tag
          and type Meta.mapped = 'mapped
          and type tag = 'tag) ->
    on_conflict:('arity, 'tag) on_conflict ->
    ?on_conflict_index:(_ Table.Index.unique, 'tag) Table.Index.t ->
    returning:('t, 'tag) Expression.t ->
    ('mapped, 'free) Expression.t ->
    ('t, 'arity) Query.t

  val group :
    from:(module Selectable.S with type model = tag and type tag = 'tag) ->
    by:('group, 'tag) Expression.Column.t ->
    ?limit:int ->
    ?order_by:'tag Order_by.t ->
    ?where:(bool, 'tag) Expression.t ->
    (('group, 'tag Expression.aggregated) Expression.t ->
    ('what, 'tag Expression.aggregated) Expression.t) ->
    ('what, many) Query.t

  val select :
    from:(module Selectable.S with type model = tag and type tag = 'tag) ->
    ?for':'tag Expression.For.t ->
    ?limit:int ->
    ?order_by:'tag Order_by.t ->
    ?skip_locked:bool ->
    ?where:(bool, 'tag) Expression.t ->
    ('t, 'tag) Expression.t ->
    ('t, many) Query.t

  val select_unique :
    from:(module Selectable.S with type model = tag and type tag = 'tag) ->
    ('indexed Table.Index.unique, 'tag) Table.Index.t ->
    ('indexed, 'tag) Expression.List.t ->
    ?for':'tag Expression.For.t ->
    ?skip_locked:bool ->
    ?where:(bool, 'tag) Expression.t ->
    ('t, 'tag) Expression.t ->
    ('t, one_maybe) Query.t

  val select_one :
    from:(module Selectable.S with type model = tag and type tag = 'tag) ->
    ?for':'tag Expression.For.t ->
    ?order_by:'tag Order_by.t ->
    ?skip_locked:bool ->
    ?where:(bool, 'tag) Expression.t ->
    ('t, 'tag) Expression.t ->
    ('t, one_maybe) Query.t

  val update :
    (module Table.S with type model = tag and type tag = 'tag) ->
    ?where:(bool, 'tag) Expression.t ->
    'tag Expression.assignment list ->
    (unit, zero) Query.t

  val update_returning :
    (module Table.S with type model = tag and type tag = 'tag) ->
    ?where:(bool, 'tag) Expression.t ->
    returning:('t, 'tag) Expression.t ->
    'tag Expression.assignment list ->
    ('t, many) Query.t

  val update_unique :
    (module Table.S with type model = tag and type tag = 'tag) ->
    ('indexed Table.Index.unique, 'tag) Table.Index.t ->
    ('indexed, 'tag) Expression.List.t ->
    ?where:(bool, 'tag) Expression.t ->
    returning:('t, 'tag) Expression.t ->
    'tag Expression.assignment list ->
    ('t, one_maybe) Query.t

  val update_from_returning :
    (module Table.S with type model = tag and type tag = 'tag) ->
    from:(module Selectable.S with type model = tag and type tag = 'from) ->
    ?where:(('from, 'tag) mapper -> (bool, 'tag) Expression.t) ->
    returning:(('from, 'tag) mapper -> ('t, 'tag) Expression.t) ->
    (('from, 'tag) mapper -> 'tag Expression.assignment list) ->
    ('t, many) Query.t

  val update_from_unique :
    (module Table.S with type model = tag and type tag = 'tag) ->
    ('indexed Table.Index.unique, 'tag) Table.Index.t ->
    ('indexed, 'tag) Expression.List.t ->
    from:(module Selectable.S with type model = tag and type tag = 'from) ->
    ?where:(('from, 'tag) mapper -> (bool, 'tag) Expression.t) ->
    returning:(('from, 'tag) mapper -> ('t, 'tag) Expression.t) ->
    (('from, 'tag) mapper -> 'tag Expression.assignment list) ->
    ('t, one_maybe) Query.t

  (** Queries tracking the version of the model held by a database, in
      {!metadata}. *)
  module Versioning : sig
    (** [current] selects the version of the model held by the database. *)
    val current : (Semver.t, one_maybe) Query.t

    (** [record] records that the database holds the model at {!version}. *)
    val record : (unit, zero) Query.t
  end
end

type t = (module S)
