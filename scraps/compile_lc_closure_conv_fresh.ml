(** An example of implementing of closure conversion for a functional language.

    Closure conversion is a way of implementing anonymous functions (i.e. lambda
    expressions) in a way that avoids expensive substitutions, and can be easily
    translated to low level code. It involves compiling functions into a pair of
    the “code” of the function and the bindings that the function captures from
    the environment.

    The important part of closure conversion can be found in {!Clos.convert},
    when translating {!Core.Fun}s.

    Later on, this language could be translated to a lower level target language
    like LLVM IR or Wasm. Some examples of what this might look like can be
    found in the following files:

    - misc-llvm-ir/closures.ll
    - misc-wasm/closures-nested-env.wat
    - misc-wasm/closures-inline-env.wat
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

module Core = struct

  module Local = Fresh ()
  module Local_set = Set.Make (Local)
  module Local_map = Map.Make (Local)

  type expr =
    | Var of Local.t                (* variable occurrences *)
    | Let of Local.t * expr * expr  (* let bindings *)
    | Fun of Local.t list * expr    (* function literals *)
    | Fun_app of expr * expr list   (* function applications *)
    | Tuple of expr list            (* tuple literals *)
    | Tuple_proj of expr * int      (* tuple projections *)
    | Int of int                    (* integer literals *)
    | Int_add of expr * expr        (* integer addition *)
    | Bool of bool                  (* boolean literals *)

  let rec free_vars (e : expr) : Local_set.t =
    let module S = Local_set in
    match e with
    | Var id -> S.singleton id
    | Let (id, def, body) -> S.union (free_vars def) (S.remove id (free_vars body))
    | Fun (params, body) -> params |> List.fold_left (Fun.flip S.remove) (free_vars body)
    | Fun_app (fun_, args) -> S.union (free_vars fun_) (args |> List.map free_vars |> List.fold_left S.union S.empty)
    | Tuple elems -> elems |> List.map free_vars |> List.fold_left S.union S.empty
    | Tuple_proj (tuple, _) -> free_vars tuple
    | Int _ | Bool _ -> S.empty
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
      | Let (id, def, body) ->
          eval (env |> Local_map.add id (eval env def)) body
      | Fun (param_ids, body) ->
          Fun (param_ids, (env, body))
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
      | Bool b -> Bool b

    let eval (e : expr) : value =
      eval Local_map.empty e

  end

end

(** Closure converted lambda calculus *)
module Clos = struct

  module Local = Core.Local
  module Local_map = Core.Local_map

  type expr =
    | Var of Local.t                  (* variable occurrences *)
    | Let of Local.t * expr * expr    (* let bindings *)
    | Clos of expr * code             (* closures *)
    | Clos_app of expr * expr list    (* closure applications *)
    | Tuple of expr list              (* tuples *)
    | Tuple_proj of expr * int        (* tuple projections *)
    | Int of int                      (* integer literals *)
    | Int_add of expr * expr        (* integer addition *)
    | Bool of bool                    (* boolean literals *)

  (** The code of a function. This is closed - i.e. the body expression contains
      no free variables other than the id of the environment, and the ids of the
      parameters. This means we can easily lift these to top-level definitions
      during later stages of compilation. *)
  and code =
    Code of Local.t * Local.t list * expr

  (** Closure convert an expression *)
  let convert (e : Core.expr) : expr =
    (* Recursive helper function with an environment of substitutions that maps
       captured variables to projections off an environment tuple, while leaving
       regular parameters alone. *)
    let rec go (locals : expr Local_map.t) (e : Core.expr) : expr =
      match e with
      | Core.Var id ->
          Local_map.find id locals

      | Core.Let (id, def, body) ->
          let def = go locals def in
          let body = go (locals |> Local_map.add id (Var id)) body in
          Let (id, def, body)

      (* The main, interesting part of the translation! *)
      | Core.Fun (params, body) as fun_ ->
          let env_id = Local.fresh () in

          (* Find the variables that the function captures *)
          let fvs = Core.free_vars fun_ |> Core.Local_set.to_list in

          (* A tuple containing the captured variable *)
          let env_tuple = Tuple (fvs |> List.map (fun id -> Var id)) in

          (* Translate the body of the function *)
          let body =
            let env = List.to_seq fvs |> Seq.mapi (fun i id -> id, Tuple_proj (Var env_id, i)) in
            let params = List.to_seq params |> Seq.map (fun id -> id, Var id) in
            go (Seq.append env params |> Local_map.of_seq) body
          in

          (* Return a closure instantiated with the captured variables *)
          Clos (env_tuple, Code (env_id, params, body))

      | Core.Fun_app (fun_, args) ->
          let clos = go locals fun_ in
          let args = args |> List.map (go locals) in
          Clos_app (clos, args)

      | Core.Tuple elems ->
          Tuple (elems |> List.map (go locals))

      | Core.Tuple_proj (tuple, index) ->
          Tuple_proj (go locals tuple, index)

      | Core.Int i -> Int i

      | Core.Int_add (expr0, expr1) ->
          Int_add (go locals expr0, go locals expr1)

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
      | Let (id, def, body) ->
          eval (env |> Local_map.add id (eval env def)) body
      | Clos (clos_env, code) ->
          Clos (eval env clos_env, code)
      | Clos_app (fun_, args) ->
          let args = List.to_seq args |> Seq.map (eval env) in
          begin match eval env fun_ with
          | Clos (clos_env, Code (env_id, param_ids, body)) ->
              let env =
                Local_map.singleton env_id clos_env
                |> Local_map.add_seq (Seq.zip (List.to_seq param_ids) args)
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
      | Bool b -> Bool b

    let eval (e : expr) : value =
      eval Local_map.empty e

  end

end


let () = begin

  let module Build = struct

    let ( let$ ) def body =
      let id = Core.Local.fresh () in
      Core.Let (id, def, body (Core.Var id))

    let fun_ arity body =
      let params = List.init arity (fun _ -> Core.Local.fresh ()) in
      Core.Fun (params, body (params |> List.map (fun id -> Core.Var id)))

    let ( $ ) fun_ args = Core.Fun_app (fun_, args)

    let int i = Core.Int i
    let bool b = Core.Bool b

    let ( + ) expr0 expr1 = Core.Int_add (expr0, expr1)

  end in

  let rec decode (v : Clos.Interpret.value) : Core.Interpret.value =
    match v with
    | Clos.Interpret.Clos (env, Code (env_id, param_ids, _)) ->
        Core.Interpret.Fun (param_ids,
          (Core.Local_map.singleton env_id (decode env),
            failwith "decode body"))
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
      fun_ 1 @@ fun [x] ->
        let$ g = fun_ 0 @@ fun [] -> x in g

    let h =
      fun_ 0 @@ fun [] ->
        fun_ 0 @@ fun [] -> int 3

    let curried_add =
      fun_ 1 @@ fun [x] ->
        fun_ 1 @@ fun [y] ->
          x + y

    let local_capture =
      fun_ 1 @@ fun [x] ->
        let$ a = x + int 1 in
        let$ inner = fun_ 1 @@ fun [y] -> y + a + x in
        inner

  end in

  test_convert (f $ [int 4] $ []) (* = int 4 *);
  test_convert (h $ [] $ []) (* = int 3 *);
  test_convert (curried_add $ [int 3] $ [int 5]) (* = int 8 *);
  test_convert (local_capture $ [int 1] $ [int 2]) (* = int 5 *);

end
