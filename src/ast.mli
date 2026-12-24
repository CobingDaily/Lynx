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

type type' =
  | IntT
  | FloatT
  | BoolT
  | CharT
  | StringT
  | ClosureT
  | ListT of type' option
;;


type 'a env
type type_env = type' env
type val_env = value env


and value =
  | Int of int
  | Float of float
  | Bool of bool
  | Char of char
  | String of string
  | Closure of string * expr * val_env ref (* (param, body, mutable env)
                                          Mutable env for tying the
                                          recursive knot in letrec. *)
  | List of value list


and expr =
  | Value of value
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

val string_of_expr : expr -> string
val string_of_value : value -> string

val define : string -> 'a -> 'a env -> 'a env
val lookup_opt : string -> 'a env -> 'a option
val lookup : string -> 'a env -> 'a

val fresh_type_env : type_env
val fresh_val_env : val_env
