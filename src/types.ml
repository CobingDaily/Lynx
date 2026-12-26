type ty =
  | IntT
  | FloatT
  | BoolT
  | CharT
  | StringT
  | ListT of ty
  | FuncT of ty * ty
;;

let rec (ty_of_wty: Ast.wty -> ty) = function
  | NameWT "Int" -> IntT
  | NameWT "Float" -> FloatT
  | NameWT "Bool" -> BoolT
  | NameWT "Char" -> CharT
  | NameWT "String" -> StringT
  | NameWT other-> failwith @@ "annotation " ^ other ^ " is not a valid Lynx type"
  | ListWT inner -> ListT (ty_of_wty inner)
  | FuncWT (dom, cod) -> FuncT (ty_of_wty dom, ty_of_wty cod)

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
