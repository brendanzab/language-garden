(** A variant of [compile_lc_closure_conv_fresh.ml] that supports pretty
    printing where name hints are stored on binders in the AST.

    The advantage of this is that fresh variables can be made “immediate” which
    reduces indirections and could improve performance. The downside is that
    juggling the names in ASTs in more annoying.
*)

(** Create a new namespace of fresh variables *)
module Fresh () : sig

  type t [@@immediate]

  val fresh : unit -> t

  val compare : t -> t -> int
  val equal : t -> t -> bool
  val hash : t -> int

end = struct

  include Int

  (** A mutable reference that stores id of the next fresh variable. We allow
      this to wrap past {!Int.max_int}. Once {!Int.minus_one} is reached, no
      new ids are available.

      This is unlikely to ever happen in batch-compiled programs, but could be
      an issue if we used this approach in long-running language servers. *)
  let next_id = ref 0

  let fresh hint =
    let id = !next_id in
    if id = Int.minus_one then failwith "overflow";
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
    | Int_add of expr * expr        (* integer addition *)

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
    | Int _ -> S.empty
    | Int_add (expr0, expr1) -> S.union (free_vars expr0) (free_vars expr1)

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
      | Int_add (expr0, expr1) ->
          begin match eval env expr0, eval env expr1 with
          | Int i0, Int i1 -> Int (i0 + i1)
          | _ -> failwith "eval"
          end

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
          pp_add_expr locals expr

    and pp_add_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Int_add (expr0, expr1) ->
          Format.ldprintf "%t@ +@ %t" [
            pp_add_expr locals expr0;
            pp_proj_expr locals expr1;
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
      | Fun_app (fun_, args) ->
          Format.ldprintf "@[%t(%t)@]" [
            pp_atomic_expr locals fun_;
            pp_list (pp_expr locals) args ~pp_sep:pp_comma_sep;
          ]
      | Tuple [elem] -> Format.ldprintf "@[(%t,)@]" [pp_expr locals elem]
      | Tuple elems -> Format.ldprintf "@[(%t)@]" [pp_list (pp_expr locals) elems ~pp_sep:pp_comma_sep]
      | Int i -> Format.ldprintf "%i" [i]
      | Let _ | Fun _ | Int_add _ | Tuple_proj _ as expr ->
          Format.ldprintf "@[(%t)@]" [pp_expr locals expr]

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
    | Int_add of expr * expr          (* integer addition *)

  (** A name hint (for pretty printing) paired with a fresh identifier *)
  and binder = string * Local.t

  (** The code of a function. This is closed - i.e. the expression contains
      no free variables other than the id of the environment, and the ids of the
      parameters. This means we can easily lift these to top-level definitions
      during later stages of compilation. *)
  and code =
    | Code of binder * binder list * expr

  (** Closure convert an expression *)
  let convert (e : Core.expr) : expr =
    (* Recursive helper function with an environment of substitutions that maps
       captured variables to projections off an environment tuple *)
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
          let fvs = Core.free_vars fun_ |> Core.Local_set.to_list in

          (* A tuple containing the captured variables *)
          let env_tuple = Tuple (fvs |> List.map (fun id -> Var id)) in

          (* Translate the body of the function *)
          let body =
            let env = List.to_seq fvs |> Seq.mapi (fun i id -> id, Tuple_proj (Var env_id, i)) in
            let params = List.to_seq params |> Seq.map (fun (_, id) -> id, Var id) in
            go (Seq.append env params |> Local_map.of_seq) body
          in

          (* Return a closure instantiated with the captured variables *)
          Clos (env_tuple, Code (("env", env_id), params, body))

      | Core.Fun_app (fun_, args) ->
          let clos = go env fun_ in
          let args = args |> List.map (go env) in
          Clos_app (clos, args)

      | Core.Tuple elems -> Tuple (elems |> List.map (go env))
      | Core.Tuple_proj (tuple, index) -> Tuple_proj (go env tuple, index)
      | Core.Int i -> Int i
      | Core.Int_add (expr0, expr1) -> Int_add (go env expr0, go env expr1)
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
      | Int_add (expr0, expr1) ->
          begin match eval env expr0, eval env expr1 with
          | Int i0, Int i1 -> Int (i0 + i1)
          | _ -> failwith "eval"
          end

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
          pp_add_expr locals expr

    and pp_add_expr (locals : Locals.t) (expr : expr) =
      match expr with
      | Int_add (expr0, expr1) ->
          Format.ldprintf "%t@ +@ %t" [
            pp_add_expr locals expr0;
            pp_proj_expr locals expr1;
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
      | Clos (env, code) ->
          Format.ldprintf "@[<hv>Clos(@;<0 2>%t,@;<1 2>%t@;<0 0>)@]" [
            pp_code code;
            pp_expr locals env;
          ]
      | Clos_app (fun_, args) ->
          Format.ldprintf "@[%t(%t)@]" [
            pp_atomic_expr locals fun_;
            pp_list (pp_expr locals) args ~pp_sep:pp_comma_sep;
          ]
      | Tuple [elem] -> Format.ldprintf "@[(%t,)@]" [pp_expr locals elem]
      | Tuple elems -> Format.ldprintf "@[(%t)@]" [pp_list (pp_expr locals) elems ~pp_sep:pp_comma_sep]
      | Int i -> Format.ldprintf "%i" [i]
      | Let _ | Int_add _ | Tuple_proj _ as expr ->
          Format.ldprintf "@[(%t)@]" [pp_expr locals expr]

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


let () = begin

  let module Build = struct

    let ( let$ ) (name, def) body =
      let id = Core.Local.fresh () in
      Core.Let ((name, id), def, body (Core.Var id))

    let fun_ names body =
      let params = names |> List.map (fun name -> name, Core.Local.fresh ()) in
      Core.Fun (params, body (params |> List.map (fun (_, id) -> Core.Var id)))

    let ( $ ) fun_ args = Core.Fun_app (fun_, args)

    let int i = Core.Int i

    let ( + ) expr0 expr1 = Core.Int_add (expr0, expr1)

  end in

  let rec decode (v : Clos.Interpret.value) : Core.Interpret.value =
    match v with
    | Clos.Interpret.Clos (_, Code (_, _, _)) -> failwith "decode closure"
    | Clos.Interpret.Tuple elems -> Core.Interpret.Tuple (elems |> List.map decode)
    | Clos.Interpret.Int i -> Core.Interpret.Int i
    | Clos.Interpret.Bool b -> Core.Interpret.Bool b
  in

  let test_convert (expr : Core.expr) =
    let core_value = Core.Interpret.eval expr in
    let clos_value = Clos.Interpret.eval (Clos.convert expr) in
    assert (core_value = decode clos_value)
  in

  let open Build in

  (*
    fun f(x : I32) : fun () -> I32 :=
      let g := fun () -> x;
      g;

    fun h() : fun () -> I32 :=
      fun() -> 3;

    fun curried-add(x : I32) : fun (I32) -> I32 :=
      fun(y) -> x + y;

    -- https://github.com/WebAssembly/spec/blob/main/proposals/gc/Overview.md#closures
    fun local-capture(x : I32) : fun (I32) -> I32 :=
      let a := x + 1;
      let inner := fun (y : I32) -> y + a + x;
      inner;
  *)

  let[@warning "-partial-match"] open struct

    let f =
      fun_ ["x"] @@ fun [x] ->
        let$ g = "g", fun_ [] @@ fun [] -> x in g

    let h =
      fun_ [] @@ fun [] ->
        fun_ [] @@ fun [] -> int 3

    let curried_add =
      fun_ ["x"] @@ fun [x] ->
        fun_ ["y"] @@ fun [y] ->
          x + y

    let local_capture =
      fun_ ["x"] @@ fun [x] ->
        let$ a = "a", x + int 1 in
        let$ inner = "inner", fun_ ["y"] @@ fun [y] -> y + a + x in
        inner

  end in

  test_convert (f $ [int 4] $ []) (* = int 4 *);
  test_convert (h $ [] $ []) (* = int 3 *);
  test_convert (curried_add $ [int 3] $ [int 5]) (* = int 8 *);
  test_convert (local_capture $ [int 1] $ [int 2]) (* = int 5 *);

end
