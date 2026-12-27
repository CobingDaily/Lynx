open Ast
open Types

let get_e (e, _ : expr * ty) = e
let get_ty (_, t : expr * ty) = t
let pp_expr_ty (e, t) = Printf.sprintf "(%s : %s)" (string_of_expr e) (string_of_ty t)

let fail_incompatible_for l r s =
  failwith (pp_expr_ty l ^ " and " ^ pp_expr_ty r ^ " are incompatible for " ^ s)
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

let tc_equality l r = match (get_ty l, get_ty r) with
  | IntT,    IntT       
  | FloatT,  FloatT   
  | BoolT,   BoolT     
  | CharT,   CharT     
  | StringT, StringT 
  | ListT _, ListT _ -> BoolT
  | (_, _) -> fail_incompatible_for l r "equality comparison"
;;

(* Used to typecheck all comparisons other than `Equals`
   Fails when comparing two ListT's (unlike tc_equality) *)
let tc_inequality_comparison l r = match (get_ty l, get_ty r) with
  | IntT,    IntT  
  | FloatT,  FloatT
  | BoolT,   BoolT 
  | CharT,   CharT 
  | StringT, StringT -> BoolT
  | (_, _) -> fail_incompatible_for l r "inequality comparison"
;;


let tc_binop binop l r =
  begin match binop with
  | Add          -> tc_addition      
  | Sub          -> tc_subtraction   
  | Mul          -> tc_multiplication
  | Div          -> tc_division      
  | Equals       -> tc_equality
  | GreaterThan  -> tc_inequality_comparison 
  | LessThan     -> tc_inequality_comparison 
  | GreaterEqual -> tc_inequality_comparison 
  | LessEqual    -> tc_inequality_comparison 
  end l r
;;

let tc_unop op et =
  match (op, get_ty et) with
  | UnaryMinus, IntT -> IntT
  | UnaryMinus, FloatT -> FloatT
  | (UnaryMinus, _) -> failwith ("expression " ^ pp_expr_ty et ^ " cannot be negated")
;;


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
  | UnOp (op, e) ->
      let t = synth ctx e in
      tc_unop op (e, t)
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
  | LetRec (name, value, body) ->
      begin match value with
      | Anno (e, wty) ->
          let t = ty_of_wty wty in
          let ctx = define name t ctx in
          check ctx e t;
          synth ctx body
      | _ -> failwith ("let rec " ^ name ^ " needs an annotation")
      end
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

and check (ctx : ty env) (e : expr) (a : ty) = match e, a with
  | Let (name, value, body), _ ->
      let a1 = synth ctx value in
      let ctx = define name a1 ctx in
      check ctx body a;
  | LetRec (name, value, body), _ ->
      begin match value with
      | Anno (e, wty) ->
          let t = ty_of_wty wty in
          let ctx = define name t ctx in
          check ctx e t;
          check ctx body a;
      | _ -> failwith ("let rec " ^ name ^ " needs an annotation")
      end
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
