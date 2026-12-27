open Ast

let do_add = function
  | Int x, Int y -> Int (x + y)
  | Float x, Float y -> Float (x +. y)
  | String a, String b -> String (a ^ b)
  | _ -> failwith "incompatible types for addition"
;;

let do_sub = function
  | Int x, Int y -> Int (x - y)
  | Float x, Float y -> Float (x -. y)
  | _ -> failwith "incompatible types for subtraction"
;;

let do_mul = function
  | Int x, Int y -> Int (x * y)
  | Float x, Float y -> Float (x *. y)
  | Char c, Int n
  | Int n, Char c -> String (String.make n c)
  | Int n, String s
  | String s, Int n -> 
      let list = List.init n (fun _ -> s) in
      String (String.concat "" list)
  | _ -> failwith "incompatible types for multiplication"
;;

let do_div = function
    | _, Int 0 | _, Float 0.0 -> failwith "division by zero"
    | Int x, Int y -> Int (x / y)
    | Float x, Float y -> Float (x /. y)
    | _ -> failwith "incompatible types for division"
;;

let are_values_equal (operator: 'a. 'a -> 'a -> bool) = function
  | Int a, Int b       -> Bool (operator a b)
  | Float a, Float b   -> Bool (operator a b)
  | Bool a, Bool b     -> Bool (operator a b)
  | Char a, Char b     -> Bool (operator a b)
  | String a, String b -> Bool (operator a b)
  | List a, List b     -> Bool (operator a b)
  | _ -> failwith "incompatible types for comparison"
;;

let do_negate = function
  | Int x   -> Int (-x)
  | Float x -> Float (-.x)
  | _ -> failwith "Unary Minus needs Int/Float operand"
;;

let is_true = function 
  | Bool false
  | String ""
  | Int 0
  | Float 0.0 -> false
  | _ -> true
;;

let rec do_apply = function
  | Closure (param_name, body_expr, closed_env), arg_value ->
      let env' = define param_name arg_value !closed_env in
      eval env' body_expr
  | _ -> failwith "not a function"



and eval env = function
  | Anno (e, _) -> eval env e
  | IntLit n -> Int n
  | FloatLit x -> Float x
  | BoolLit b -> Bool b
  | CharLit c -> Char c
  | StringLit s -> String s
  | Var name -> lookup name env
                 ~if_none:(fun () -> failwith (Printf.sprintf "Unknown name %s" name))
  | ListExpr expr_list ->
      List (List.map (eval env) expr_list)
  | Cons (first_expr, rest_expr) ->
      let first_value = eval env first_expr in
      let rest_value  = eval env rest_expr  in
      begin match rest_value with
      | List values -> List (first_value :: values)
      | _ -> failwith "second operand is not a list"
      end
  | Let (name, expr, body_expr) -> 
      let value = eval env expr in
      let env' = define name value env in
      (eval env' body_expr)
  | LetRec (name, expr, body_expr) -> 
      let env_ref = ref env in
      let value = eval !env_ref expr in
      env_ref := define name value !env_ref;
      begin match value with
      | Closure (_, _, closure_env_ref) -> closure_env_ref := !env_ref;
      | _ -> ()
      end;
      eval !env_ref body_expr
  | Func (param_name, body_expr) -> 
      let env_ref = ref env in
      Closure (param_name, body_expr, env_ref)
  | Apply (func_expr, arg_expr) -> 
     let func_value = eval env func_expr in
     let arg_value = eval env arg_expr in
     do_apply (func_value, arg_value)
  | IfElse (cond_expr, then_expr, else_expr) ->
      let condition_value = eval env cond_expr in
      if (is_true condition_value)
      then eval env then_expr
              else eval env else_expr
  | UnOp (UnaryMinus, expr) ->
      let value_to_negate = eval env expr in
      do_negate value_to_negate
  | BinOp (op, left_expr, right_expr) ->
      let left_value = eval env left_expr in
      let right_value = eval env right_expr in
      let do_binop = begin match op with
           | Add    -> do_add 
           | Sub    -> do_sub 
           | Mul    -> do_mul 
           | Div    -> do_div 
           | Equals       -> are_values_equal ( = )
           | GreaterThan  -> are_values_equal ( > )
           | LessThan     -> are_values_equal ( < ) 
           | GreaterEqual -> are_values_equal ( >= ) 
           | LessEqual    -> are_values_equal ( <= ) 
      end in
      do_binop (left_value, right_value)
  | First (list_expr) ->
      let list_value = eval env list_expr in
      begin match list_value with
      | List ([]) -> failwith "cannot use `first` on empty list"
      | List (hd :: _) -> hd
      | _ -> failwith "`first` can only be used on lists"
      end
  | Rest (list_expr) ->
      let list_value = eval env list_expr in
      begin match list_value with
      | List ([]) -> failwith "cannot use `rest` on empty list"
      | List (_ :: tl) -> (List tl)
      | _ -> failwith "`rest` can only be used on lists"
      end
;;

let interpret expr ~show_type =
  let ty = Infer.typecheck expr in
  let value = eval (fresh_env : value env) expr in
  if show_type then
    string_of_value value ^ " : " ^ Types.string_of_ty ty
  else string_of_value value
;;
