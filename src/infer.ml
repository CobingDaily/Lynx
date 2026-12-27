open Ast
open Types

type expr_ty = expr * ty
let get_e ((e, _) : expr_ty) = e
let get_ty ((_, t) : expr_ty) = t
let pp_et (e, t) = Printf.sprintf "(%s : %s)" (string_of_expr e) (string_of_ty t)

let fail_incompatible_for l r s =
  failwith (pp_et l ^ " and " ^ pp_et r ^ " are incompatible for " ^ s)
;;

let tc_addition l r = match (get_ty l, get_ty r) with
  | (IntT, IntT) -> IntT
  | (FloatT, FloatT) -> FloatT
  | (StringT, StringT) -> StringT
  | (_, _) -> fail_incompatible_for l r "addition"
;;

let tc_subtraction l r = match (get_ty l, get_ty r) with
  | (IntT, IntT) -> IntT
  | (FloatT, FloatT) -> FloatT
  | (_, _) -> fail_incompatible_for l r "subtraction"
;;

let tc_multiplication l r = match (get_ty l, get_ty r) with
  | (IntT, IntT) -> IntT
  | (FloatT, FloatT) -> FloatT
  | (CharT, IntT) | (IntT, CharT) -> StringT
  | (StringT, IntT) | (IntT, StringT) -> StringT
  | (_, _) -> fail_incompatible_for l r "multiplication"
;;

let tc_division l r = match (get_ty l, get_ty r) with
  | (IntT, IntT) -> IntT
  | (FloatT, FloatT) -> FloatT
  | (_, _) -> fail_incompatible_for l r "division"
;;

let tc_equals l r = match (get_ty l, get_ty r) with
  | IntT,    IntT       
  | FloatT,  FloatT   
  | BoolT,   BoolT     
  | CharT,   CharT     
  | StringT, StringT 
  | ListT _, ListT _ -> BoolT
  | (_, _) -> fail_incompatible_for l r "equality comparison"
;;

(* Used to typecheck all comparisons other than `Equals`
   Fails when comparing two ListT's (unlike tc_equals) *)
let tc_inequality_comparison l r = match (get_ty l, get_ty r) with
  | IntT,    IntT  
  | FloatT,  FloatT
  | BoolT,   BoolT 
  | CharT,   CharT 
  | StringT, StringT -> BoolT
  | (_, _) -> fail_incompatible_for l r "inequality comparison"
;;


let tc_binop binop (l : expr_ty) (r : expr_ty) : ty =
  begin match binop with
  | Add          -> tc_addition      
  | Sub          -> tc_subtraction   
  | Mul          -> tc_multiplication
  | Div          -> tc_division      
  | Equals       -> tc_equals
  | GreaterThan  -> tc_inequality_comparison 
  | LessThan     -> tc_inequality_comparison 
  | GreaterEqual -> tc_inequality_comparison 
  | LessEqual    -> tc_inequality_comparison 
  end l r
;;

(* let tc_unop op expr_type = *)
(*   match op with *)
(*   | UnaryMinus ->  *)
(*       begin match expr_type with *)
(*       | IntT -> IntT *)
(*       | FloatT -> FloatT *)
(*       | _ -> fail_tc "negated unexpected type" *)
(*       end *)
(* ;; *)

(* let tc_list_expr = function *)
(*   | [] -> ListT (None) *)
(*   | (hd :: _) as type_list -> *)
(*     let items_same_type = List.for_all (fun ty -> ty = hd) type_list in *)
(*     if items_same_type then ListT (Some hd) *)
(*     else fail_tc "list items must be of same type" *)
(* ;; *)

(* let tc_cons first_type rest_type = *)
(*   begin match rest_type with *)
(*     | ListT (None) -> ListT (Some first_type) *)
(*     | ListT (Some ty) -> *)
(*         if first_type = ty then ListT (Some ty) *)
(*         else fail_tc "in cons (::) left operand must match the type of list items" *)
(*     | _ -> fail_tc "in cons (::) right operand must be a list" *)
(*   end *)
(* ;; *)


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
  | BinOp (op, l, r) -> 
      let l_ty = synth ctx l in
      let r_ty = synth ctx r in
      tc_binop op (l, l_ty) (r, r_ty)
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
