open Ast
open Types

let rec synth (ctx : ty env) = function
  | Anno (_, _) -> failwith "Anno"
  | _ -> failwith "todo"

and check (ctx : ty env) (t : ty) = function
  | Anno (_, _) -> failwith "Anno"
  | _ -> failwith "todo"
