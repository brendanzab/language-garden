(** Type inference for a simply typed lambda calculus using a union-find data
    structure. *)

(** Union find data structure with path compression and linking-by-rank.
    Based on Section 2.2 of {{: https://doi.org/10.1007/s10817-017-9431-7}
    Charguéraud and Pottier 2019}.
*)
module Union_find : sig

  type 'a elem

  val make : 'a -> 'a elem
  val get : 'a elem -> 'a
  val set : 'a elem -> 'a -> unit
  val eq : 'a elem -> 'a elem -> bool
  val union : 'a elem -> 'a elem -> 'a elem
  val find : 'a elem -> 'a elem

end = struct

  type rank = int

  type 'a elem =
    'a content ref

  and 'a content =
    | Link of 'a elem
    | Root of rank * 'a

  let make v =
    ref (Root (0, v))

  let rec find x =
    match !x with
    | Root (_, _) -> x
    | Link y ->
        let z = find y in
        x := Link z;        (* Path compression *)
        z

  let get x =
    let x = find x in
    match !x with
    | Root (_, v) -> v
    | Link _ -> assert false

  let set x v =
    let x = find x in
    match !x with
    | Root (r, _) -> x := Root (r, v)
    | Link _ -> assert false

  let link x y =
    if x == y then x else
      match !x, !y with
      | Root (rx, _), Root (ry, _) when rx < ry -> x := Link y; y
      | Root (rx, _), Root (ry, _) when rx > ry -> y := Link x; x
      | Root (rx, vx), Root (_, _) -> y := Link x; x := Root (rx + 1, vx); x
      | _, _ -> assert false

  let union x y =
    link (find x) (find y)

  let eq x y =
    find x == find y

end

module Type = struct

  type t =
    | Meta of meta
    | Fun of t * t
    | Int

  and meta =
    meta_state Union_find.elem

  and meta_state =
    | Solved of t
    | Unsolved

end

module Expr = struct

  type t =
    | Var of string
    | Let of string * t * t
    | Lam of string * t
    | App of t * t
    | Int of int
    | Add of t * t

end

module Typing : sig

  val unify : Type.t -> Type.t -> bool
  val infer : Expr.t -> (Type.t, string) result

end = struct

  exception Type_error of string

  let type_error msg =
    raise (Type_error msg)

  let metas : Type.meta Dynarray.t =
    Dynarray.create ()

  let fresh_meta () : Type.t =
    let m = Union_find.make Type.Unsolved in
    Dynarray.add_last metas m;
    Type.Meta m

  let rec occurs (m : Type.meta) (t : Type.t) : unit =
    match t with
    | Type.Meta m' when Union_find.eq m m' ->
        type_error "infinite type"
    | Type.Meta m' ->
        begin match Union_find.get m' with
        | Solved ty -> occurs m ty
        | Unsolved -> ()
        end
    | Type.Fun (param_ty, result_ty) ->
        occurs m param_ty;
        occurs m result_ty
    | Type.Int -> ()

  let rec unify (ty1 : Type.t) (ty2 : Type.t) : unit =
    match ty1, ty2 with
    | Type.Meta m1, Type.Meta m2 when Union_find.eq m1 m2 -> ()
    | Type.Meta m, ty | ty, Type.Meta m ->
        occurs m ty;
        Union_find.set m (Type.Solved ty)
    | Type.Int, Int -> ()
    | Type.Fun (param_ty1, result_ty1), Type.Fun (param_ty2, result_ty2) ->
        unify param_ty1 param_ty2;
        unify result_ty1 result_ty2
    | _, _ ->
        type_error "mismatched types"

  let rec infer (ctx : (string * Type.t) list) (expr : Expr.t) : Type.t =
    match expr with
    | Expr.Var x -> List.assoc x ctx
    | Expr.Let (x, def, body) ->
        let def_ty = infer ctx def in
        infer ((x, def_ty) :: ctx) body
    | Expr.Lam (x, body) ->
        let param_ty = fresh_meta () in
        let body_ty = infer ((x, param_ty) :: ctx) body in
        Type.Fun (param_ty, body_ty)
    | Expr.App (fun_, arg) ->
        let fun_ty = infer ctx fun_ in
        let param_ty = infer ctx arg in
        let body_ty = fresh_meta () in
        unify fun_ty (Type.Fun (param_ty, body_ty));
        body_ty
    | Expr.Int _ -> Type.Int
    | Expr.Add (lhs, rhs) ->
        let lhs_ty = infer ctx lhs in
        let rhs_ty = infer ctx rhs in
        unify lhs_ty Type.Int;
        unify rhs_ty Type.Int;
        Type.Int


  (** Public API *)

  let unify (ty1 : Type.t) (ty2 : Type.t) : bool =
    try unify ty1 ty2; true with
    | Type_error _ -> false

  let infer (expr : Expr.t) : (Type.t, string) result =
    try
      let ty = infer [] expr in
      metas |> Dynarray.iter @@ begin fun m ->
        match Union_find.get m with
        | Type.Solved _ -> ()
        | Type.Unsolved -> type_error "type annotations needed"
      end;
      Dynarray.clear metas;
      Ok ty
    with
    | Type_error msg -> Error msg

end

let () = begin

  Printexc.record_backtrace true;

  assert Typing.(infer (Int 42) |> Result.get_ok |> unify Int);
  assert Typing.(infer (Lam ("x", Add (Var "x", Int 1))) |> Result.get_ok |> unify (Fun (Int, Int)));

end
