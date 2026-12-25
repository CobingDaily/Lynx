
let types () =
  let open Types in
  assert (string_of_ty @@ FuncT (IntT, FuncT (IntT, IntT)) = "Int -> Int -> Int");
  assert (string_of_ty @@ FuncT (FuncT (IntT, IntT), IntT) = "(Int -> Int) -> Int");
  assert (string_of_ty @@ (ListT (ListT IntT)) = "List (List Int)");
  assert (string_of_ty @@ (ListT (FuncT (IntT, IntT))) = "List (Int -> Int)");
  assert (string_of_ty @@ (FuncT ((ListT IntT), IntT)) = "List Int -> Int");
;;
  


let () =
  types ();
;;
