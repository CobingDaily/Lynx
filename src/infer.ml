open Ast
open Types

(** The mutually recursive functions of bidirectional typing
    val synth : ty env -> expr -> ty
    val check : ty env -> expr -> ty -> unit

    Jana Dunfield and Neel Krishnaswami. 2021. Bidirectional Typing. ACM Comput. Surv. 54, 5, Article 98 (June 2022), 38 pages.
    https://doi.org/10.1145/3450952
 *)

let rec synth (ctx : ty env) = function
  | Anno (e, wt) ->
      let t = ty_of_wty wt in
      check ctx e t;
      t
  | IntLit _ -> IntT
  | FloatLit _ -> FloatT
  | BoolLit _ -> BoolT
  | CharLit _ -> CharT
  | StringLit _ -> StringT
  | Var x -> lookup x ctx
              ~if_none:(fun () -> failwith ("unbound variable " ^ x))
  | Apply (f, arg) ->
      begin match synth ctx f with
      | FuncT (a, b) -> 
          check ctx arg a;
          b
      | t -> failwith (string_of_expr f ^ " is applied to an argument\
                       , but it is not a function: its type is " ^ string_of_ty t)
      end
  | Func (_, _) as e ->
      failwith ("cannot synthesize the type of " ^ string_of_expr e ^ ", annotate it")
  | Let (name, value, body) ->
      let t = synth ctx value in
      let ctx = define name t ctx in
      synth ctx body
  | IfElse (e_cond, e_then, e_else) ->
      check ctx e_cond BoolT;
      let a = synth ctx e_then in
      check ctx e_else a;
      a
  | ListExpr es ->
      begin match es with
      | hd :: tl ->
          let t = synth ctx hd in
          List.iter (fun e -> check ctx e t) tl;
          ListT t
      | [] -> failwith "cannot synthesize the type of [], annotate it"
      end
  | Cons (hd, tl) ->
      let t = ListT (synth ctx hd) in
      check ctx tl t;
      t
  | First xs -> 
      begin match synth ctx xs with
      | ListT t -> t
      | other -> failwith ("`first` is applied to " ^ string_of_expr xs ^
                           ", but it has type " ^ string_of_ty other)
      end
  | Rest xs -> 
      begin match synth ctx xs with
      | ListT t -> ListT t
      | other -> failwith ("`rest` is applied to " ^ string_of_expr xs ^
                       ", but it has type " ^ string_of_ty other)
      end
  | e -> failwith ("TODO: expr = " ^ string_of_expr e)

and check (ctx : ty env) (e : expr) (a : ty) = match e, a with
  | Let (name, value, body), _ ->
      let a1 = synth ctx value in
      let ctx = define name a1 ctx in
      check ctx body a;
  | Func (x, body), FuncT (a1, b1) ->
      let ctx = define x a1 ctx in
      check ctx body b1;
  | Func (_, _), _ ->
      failwith (string_of_expr e ^ " is a function,\
                but type " ^ string_of_ty a ^ " is expected" )
  | IfElse (e_cond, e_then, e_else), _ ->
      check ctx e_cond BoolT;
      check ctx e_then a;
      check ctx e_else a;
  | ListExpr es, (ListT a1) ->
      begin match es with
      | [] -> ()
      | hd :: tl -> 
          check ctx hd a1;
          check ctx (ListExpr tl) a;
      end
  | ListExpr _, _ ->
      failwith (string_of_expr e ^ " is a list,\
                but type " ^ string_of_ty a ^ " is expected" )
  | Cons (hd_e, tl_e), (ListT a1) ->
      check ctx hd_e a1;
      check ctx tl_e a;
  | Cons _, _ ->
      failwith (string_of_expr e ^ " is a list,\
                but type " ^ string_of_ty a ^ " is expected" )
  | _ (* switch<== *) -> 
      let b = synth ctx e in
      if b = a then ()
      else failwith 
        ("type mismatch: '" ^ string_of_expr e ^ "' has type " ^ string_of_ty b ^
         ", but type " ^ string_of_ty a ^ " is expected")
;;

(** The main typecheck function
   val typecheck : expr -> ty 
 *)
let typecheck = synth fresh_env
