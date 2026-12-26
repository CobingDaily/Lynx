open Ast
open Types
open Printf

let rec synth (ctx : ty env) = function
  | Anno (e, wt) ->
      let t = ty_of_wty wt in
      check ctx e t;
      t
  | Let (name, value, body) ->
      let a1 = synth ctx value in
      let ctx = define name a1 ctx in
      synth ctx body
  | _ -> failwith "todo"

and check (ctx : ty env) (e : expr) (a : ty) = match e with
  | Anno (e, wt) ->
      let t = ty_of_wty wt in
      check ctx e t;
  | Let (name, value, body) ->
      let a1 = synth ctx value in
      let ctx = define name a1 ctx in
      check ctx body a;
  | e (* switch<== *) -> 
      let b = synth ctx e in
      if b = a then ()
      else failwith 
        ("type mismatch: '" ^ string_of_expr e ^ "' has type " ^ string_of_ty b ^
         "but type " ^ string_of_ty a ^ " is expected")
