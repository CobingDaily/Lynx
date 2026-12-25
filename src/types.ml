type ty =
  | IntT
  | FloatT
  | BoolT
  | CharT
  | StringT
  | ListT of ty
  | FuncT of ty * ty
;;

let rec string_of_ty = function
  | IntT -> "Int"
  | FloatT -> "Float"
  | BoolT -> "Bool"
  | CharT -> "Char"
  | StringT -> "String"
  | ListT t -> 
      "List " ^
      begin match t with
        | ListT _ | FuncT _ -> "(" ^ (string_of_ty t) ^ ")"
        | _ -> string_of_ty t
      end
  | FuncT (dom, cod) -> 
      begin match dom with
        | FuncT _ -> "(" ^ (string_of_ty dom) ^ ")"
        | _ -> (string_of_ty dom)
      end ^ " -> " ^ (string_of_ty cod)
;;
