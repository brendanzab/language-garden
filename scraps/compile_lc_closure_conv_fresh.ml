(** An example of implementing of closure conversion for a functional language.

    Closure conversion is a way of implementing anonymous functions (i.e. lambda
    expressions) in a way that avoids expensive substitutions, and can be easily
    translated to low level code. It involves compiling functions into a pair of
    the “code” of the function and the bindings that the function captures from
    the environment.

    The important part of closure conversion can be found in {!Clos.convert},
    when translating {!Core.Fun}s.
*)

(** A source of fresh variables *)
module Fresh () : sig

  type t [@@immediate]

  val fresh : unit -> t

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val hash : t -> int

end = struct

  include Int

  let next_id = ref 0

  let fresh () =
    let id = !next_id in
    incr next_id;
    id

end

(** Environment for freshening names. This can be used to create pretty,
    human-readable names from opaque, fresh identifiers. *)
module Rename (Id : Map.OrderedType) : sig

  (* TODO: Come up with a better name for this module? *)

  type t

  val empty :
    ?format:(string -> int -> string) ->
    ?reserved:string list ->
    unit -> t

  val add : Id.t -> string -> t -> t
  val find : Id.t -> t -> string

  val freshen : string -> Id.t -> t -> string * t
  val freshen_list : (string * Id.t) list -> t -> string list * t

end = struct

  module String_set = Set.Make (String)
  module Id_map = Map.Make (Id)

  type t = {
    format : string -> int -> string;
    used : String_set.t;
    names : string Id_map.t;
  }

  let default_format (base : string) (attempts : int) : string =
    Printf.lsprintf "%s%i" [base; attempts]

  let empty ?(format = default_format) ?(reserved = []) () = {
    format;
    used = String_set.of_list reserved;
    names = Id_map.empty;
  }

  let add (id : Id.t) (base : string) (env : t) : t =
    let rec loop attempts env =
      let candidate = if attempts = 0 then base else env.format base attempts in
      if String_set.mem candidate env.used then
        loop (attempts + 1) env
      else
        { env with
          used = String_set.add candidate env.used;
          names = Id_map.add id candidate env.names;
        }
    in
    loop 0 env

  let find (id : Id.t) (env : t) =
    Id_map.find id env.names

  let freshen (name : string) (id : Id.t) (locals : t) : string * t =
    let locals = add id name locals in
    find id locals, locals

  let freshen_list (bindings : (string * Id.t) list) (locals : t) : string list * t =
    let locals = List.fold_right (fun (name, id) -> add id name) bindings locals in
    bindings |> List.map (fun (_, id) -> find id locals), locals

end

module Core = struct

  module Local = Fresh ()
  module Local_set = Set.Make (Local)
  module Local_map = Map.Make (Local)

  type expr =
    | Var of Local.t                (* variable occurrences *)
    | Let of binder * expr * expr   (* let bindings *)
    | Fun of binder list * expr     (* function literals *)
    | Fun_app of expr * expr list   (* function applications *)
    | Tuple of expr list            (* tuple literals *)
    | Tuple_proj of expr * int      (* tuple projections *)
    | Int of int                    (* integer literals *)
    | Bool of bool                  (* boolean literals *)

  (** A name hint (for pretty printing) paired with a fresh identifier *)
  and binder = string * Local.t

  let rec free_vars (e : expr) : Local_set.t =
    let module S = Local_set in
    match e with
    | Var id -> S.singleton id
    | Let ((_, id), def, body) -> S.union (free_vars def) (S.remove id (free_vars body))
    | Fun (params, body) -> params |> List.map snd |> List.fold_left (Fun.flip S.remove) (free_vars body)
    | Fun_app (fun_, args) -> S.union (free_vars fun_) (args |> List.map free_vars |> List.fold_left S.union S.empty)
    | Tuple elems -> elems |> List.map free_vars |> List.fold_left S.union S.empty
    | Tuple_proj (tuple, _) -> free_vars tuple
    | Int _ | Bool _ -> S.empty

  (** Tree-walking interpreter *)
  module Interpret = struct

    type value =
      | Fun of Local.t list * clos
      | Tuple of value list
      | Int of int
      | Bool of bool

    and clos =
      value Local_map.t * expr

    let rec eval (env : value Local_map.t) (e : expr) : value =
      match e with
      | Var id -> Local_map.find id env
      | Let ((_, id), def, body) ->
          eval (env |> Local_map.add id (eval env def)) body
      | Fun (params, body) ->
          Fun (List.map snd params, (env, body))
      | Fun_app (fun_, args) ->
          begin match eval env fun_ with
          | Fun (ids, (env, body)) ->
              let args = Seq.zip (List.to_seq ids) (List.to_seq args |> Seq.map (eval env)) in
              eval (env |> Local_map.add_seq args) body
          | _ -> failwith "eval"
          end
      | Tuple elems -> Tuple (elems |> List.map (eval env))
      | Tuple_proj (tuple, label) ->
          begin match eval env tuple with
          | Tuple elems -> List.nth elems label
          | _ -> failwith "eval"
          end
      | Int i -> Int i
      | Bool b -> Bool b

    let eval (e : expr) : value =
      eval Local_map.empty e

  end

  module Pretty : sig

    val pp_expr : expr -> Format.formatter -> unit

  end = struct

    module Locals = Rename (Local)

    let empty_locals =
      Locals.empty () ~reserved:["fun"; "let"; "true"; "false"]

    let pp_comma_sep ppf () = Format.fprintf ppf ",@ "
    let pp_list ?pp_sep pp_v l ppf = Format.pp_print_list (Fun.flip pp_v) ppf l ?pp_sep

    let rec pp_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Let _ as expr ->
          let rec go locals expr =
            match expr with
            | Let ((name, id), def, body) ->
                let def_name, body_locals = Locals.freshen name id locals in
                Format.ldprintf "@[<hv 2>@[let %s@ :=@]@ @[%t;@]@]@ %t" [
                  def_name;
                  pp_expr locals def;
                  go body_locals body;
                ]
            | expr -> Format.ldprintf "@[%t@]" [pp_expr locals expr]
          in
          go locals expr
      | Fun (params, body) ->
          let param_names, body_locals = Locals.freshen_list params locals in
          Format.ldprintf "@[<hv 2>@[fun(%t) =>@]@ %t@]" [
            pp_list (Format.dprintf "%s") param_names ~pp_sep:pp_comma_sep;
            pp_expr body_locals body;
          ]
      | expr ->
          pp_app_expr locals expr

    and pp_app_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Fun_app (fun_, args) ->
          Format.ldprintf "@[%t(%t)@]" [
            pp_app_expr locals fun_;
            pp_list (pp_expr locals) args ~pp_sep:pp_comma_sep;
          ]
      | expr ->
          pp_proj_expr locals expr

    and pp_proj_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Tuple_proj (head, label) ->
          Format.ldprintf "@[%t.%i@]" [pp_proj_expr locals head; label]
      | expr ->
          pp_atomic_expr locals expr

    and pp_atomic_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Var var -> Format.ldprintf "%s" [Locals.find var locals]
      | Bool true -> Format.ldprintf "true" []
      | Bool false -> Format.ldprintf "false" []
      | Int i -> Format.ldprintf "%i" [i]
      | Tuple [elem] -> Format.ldprintf "@[(%t,)@]" [pp_expr locals elem]
      | Tuple elems -> Format.ldprintf "@[(%t)@]" [pp_list (pp_expr locals) elems ~pp_sep:pp_comma_sep]
      | expr -> Format.ldprintf "@[(%t)@]" [pp_expr locals expr]

    let pp_expr (expr : expr) : Format.formatter -> unit =
      pp_expr empty_locals expr

  end

end

(** Closure converted lambda calculus *)
module Clos = struct

  module Local = Core.Local
  module Local_map = Core.Local_map

  type expr =
    | Var of Local.t                  (* variable occurrences *)
    | Let of binder * expr * expr     (* let bindings *)
    | Clos of expr * code             (* closures *)
    | Clos_app of expr * expr list    (* closure applications *)
    | Tuple of expr list              (* tuples *)
    | Tuple_proj of expr * int        (* tuple projections *)
    | Int of int                      (* integer literals *)
    | Bool of bool                    (* boolean literals *)

  (** A name hint (for pretty printing) paired with a fresh identifier *)
  and binder = string * Local.t

  (** The code of a function. This is closed - i.e. the expression contains
      no free variables other than the id of the environment, and the ids of the
      parameters. This means we can easily lift these to top-level definitions
      during later stages of compilation. *)
  and code =
    Code of binder * binder list * expr

  (** Closure convert an expression *)
  let convert (e : Core.expr) : expr =
    let rec go (env : expr Local_map.t) (e : Core.expr) : expr =
      match e with
      | Core.Var id ->
          Local_map.find id env

      | Core.Let ((name, id), def, body) ->
          let def = go env def in
          let body = go (env |> Local_map.add id (Var id)) body in
          Let ((name, id), def, body)

      (* This is the main, interesting part of the translation! *)
      | Core.Fun (params, body) as fun_ ->
          let env_id = Local.fresh () in

          (* Find the variables that the function captures *)
          let free_ids = Core.free_vars fun_ |> Core.Local_set.to_list in

          (* Translate the body of the function *)
          let body =
            let env =
              Local_map.empty
              |> Local_map.add_seq (List.to_seq free_ids |> Seq.mapi (fun i id -> id, Tuple_proj (Var id, i)))
              |> Local_map.add_seq (List.to_seq params |> Seq.map (fun (_, id) -> id, Var id))
            in
            go env body
          in

          (* Return a closure instantiated with the captured variables *)
          Clos (Tuple (free_ids |> List.map (fun id -> Var id)),
            Code (("env", env_id), params, body))

      | Core.Fun_app (fun_, args) ->
          let clos = go env fun_ in
          let args = args |> List.map (go env) in
          Clos_app (clos, args)

      | Core.Tuple elems ->
          Tuple (elems |> List.map (go env))

      | Core.Tuple_proj (tuple, index) ->
          Tuple_proj (go env tuple, index)

      | Core.Int i -> Int i
      | Core.Bool b -> Bool b
    in

    go Local_map.empty e

  (** Tree-walking interpreter *)
  module Interpret = struct

    type value =
      | Clos of value * code
      | Tuple of value list
      | Int of int
      | Bool of bool

    let rec eval (env : value Local_map.t) (e : expr) : value =
      match e with
      | Var id -> Local_map.find id env
      | Let ((_, id), def, body) ->
          eval (env |> Local_map.add id (eval env def)) body
      | Clos (clos_env, code) ->
          Clos (eval env clos_env, code)
      | Clos_app (fun_, args) ->
          let args = List.to_seq args |> Seq.map (eval env) in
          begin match eval env fun_ with
          | Clos (clos_env, Code ((_, env_id), params, body)) ->
              let env =
                Local_map.singleton env_id clos_env
                |> Local_map.add_seq (Seq.zip (List.to_seq params |> Seq.map snd) args)
              in
              eval env body
          | _ -> failwith "eval"
          end
      | Tuple elems -> Tuple (elems |> List.map (eval env))
      | Tuple_proj (tuple, label) ->
          begin match eval env tuple with
          | Tuple elems -> List.nth elems label
          | _ -> failwith "eval"
          end
      | Int i -> Int i
      | Bool b -> Bool b

    let eval (e : expr) : value =
      eval Local_map.empty e

  end

  module Pretty : sig

    val pp_expr : expr -> Format.formatter -> unit

  end = struct

    module Locals = Rename (Local)

    let empty_locals =
      Locals.empty () ~reserved:["fun"; "let"; "true"; "false"; "Clos"]

    let pp_comma_sep ppf () = Format.fprintf ppf ",@ "
    let pp_list ?pp_sep pp_v l ppf = Format.pp_print_list (Fun.flip pp_v) ppf l ?pp_sep

    let rec pp_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Let _ as expr ->
          let rec go locals expr =
            match expr with
            | Let ((name, id), def, body) ->
                let def_name, body_locals = Locals.freshen name id locals in
                Format.ldprintf "@[<hv 2>@[let %s@ :=@]@ @[%t;@]@]@ %t" [
                  def_name;
                  pp_expr locals def;
                  go body_locals body;
                ]
            | expr -> Format.ldprintf "@[%t@]" [pp_expr locals expr]
          in
          go locals expr
      | expr ->
          pp_app_expr locals expr

    and pp_app_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Clos_app (fun_, args) ->
          Format.ldprintf "@[%t(%t)@]" [
            pp_app_expr locals fun_;
            pp_list (pp_expr locals) args ~pp_sep:pp_comma_sep;
          ]
      | expr ->
          pp_proj_expr locals expr

    and pp_proj_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Tuple_proj (head, label) ->
          Format.ldprintf "@[%t.%i@]" [pp_proj_expr locals head; label]
      | expr ->
          pp_atomic_expr locals expr

    and pp_atomic_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Var var -> Format.ldprintf "%s" [Locals.find var locals]
      | Bool true -> Format.ldprintf "true" []
      | Bool false -> Format.ldprintf "false" []
      | Int i -> Format.ldprintf "%i" [i]
      | Clos (env, code) ->
          Format.ldprintf "@[<hv>Clos(@;<0 2>%t,@;<1 2>%t@;<0 0>)@]" [
            pp_code code;
            pp_expr locals env;
          ]
      | Tuple [elem] -> Format.ldprintf "@[(%t,)@]" [pp_expr locals elem]
      | Tuple elems -> Format.ldprintf "@[(%t)@]" [pp_list (pp_expr locals) elems ~pp_sep:pp_comma_sep]
      | expr -> Format.ldprintf "@[(%t)@]" [pp_expr locals expr]

    and pp_code (Code (env_bind, params, body) : code) =
      let param_names, body_locals = Locals.freshen_list (env_bind :: params) empty_locals in
      Format.ldprintf "@[<hv 2>@[fun(%t) =>@]@ %t@]" [
        pp_list (Format.dprintf "%s") param_names ~pp_sep:pp_comma_sep;
        pp_expr body_locals body;
      ]

    let pp_expr (expr : expr) : Format.formatter -> unit =
      pp_expr empty_locals expr

  end

end

(* TODO: Tests *)
