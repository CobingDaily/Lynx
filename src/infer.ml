open Ast
open Types
open Printf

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
      | t -> failwith (string_of_expr f ^ " is applied to an argument" ^
                       ", but it is not a function: its type is " ^ string_of_ty t)
      end
  | Let (name, value, body) ->
      let a1 = synth ctx value in
      let ctx = define name a1 ctx in
      synth ctx body
  | _ -> failwith "todo"

and check (ctx : ty env) (e : expr) (a : ty) = match e, a with
  | Anno (e, wt), _ ->
      let t = ty_of_wty wt in
      check ctx e t;
  | Let (name, value, body), _ ->
      let a1 = synth ctx value in
      let ctx = define name a1 ctx in
      check ctx body a;
  | Func (x, body), FuncT (a1, b1) ->
      let ctx = define x a1 ctx in
      check ctx body b1;
  | Func (_, _), _ ->
      failwith (string_of_expr e ^ " is a function" ^ ",
                but type " ^ string_of_ty a ^ "is expected" )
  | IfElse (e_cond, e_then, e_else), _ ->
      check ctx e_cond BoolT;
      check ctx e_then a;
      check ctx e_else a;
  | _ (* switch<== *) -> 
      let b = synth ctx e in
      if b = a then ()
      else failwith 
        ("type mismatch: '" ^ string_of_expr e ^ "' has type " ^ string_of_ty b ^
         "but type " ^ string_of_ty a ^ " is expected")
