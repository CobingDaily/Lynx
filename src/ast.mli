type 'a env

type unop =
  | UnaryMinus
;;

type binop = 
  | Add
  | Sub
  | Mul
  | Div
  | Equals
  | GreaterThan
  | LessThan
  | GreaterEqual
  | LessEqual
;;

(* Written (syntactic) type, different from Types.ty *)
type wty =
  | NameWT of string
  | ListWT of wty
  | FuncWT of wty * wty
;;

type expr =
  | Anno of expr * wty
  | IntLit of int
  | FloatLit of float
  | BoolLit of bool
  | CharLit of char
  | StringLit of string
  | BinOp of binop * expr * expr     (* op, left, right *)
  | UnOp of unop * expr              (* op, expr *)
  | Var of string                    (* variable name *)
  | Let of string * expr * expr      (* variable name, value, body *)
  | LetRec of string * expr * expr   (* variable name, value, body *)
  | IfElse of expr * expr * expr     (* condition, then_expr, other_expr *)
  | Func of string * expr            (* param name -> expr *)
  | Apply of expr * expr             (* function_expr argument_expr *)
  | ListExpr of expr list
  | Cons of expr * expr              (* first_expr, rest_expr *)
  | First of expr                    (* list_expr *)
  | Rest of expr                     (* list_expr *)
;;

type value =
  | Int of int
  | Float of float
  | Bool of bool
  | Char of char
  | String of string
  | List of value list
  | Closure of string * expr * value env ref (* param, body, mutable env *)
;; 

type type' =
  | IntT
  | FloatT
  | BoolT
  | CharT
  | StringT
  | ClosureT
  | ListT of type' option
;;

val string_of_expr : expr -> string
val string_of_value : value -> string

val define : string -> 'a -> 'a env -> 'a env
val lookup : string -> 'a env -> if_none:(unit -> 'a) -> 'a

val fresh_env : 'a env
