# require "sexplib";;
# open Sexplib;;

(* Expressions *)
type exprC = 
    | NumC of {n : float}
    | IdC of {x : string}
    | StrC of {s : string}
    | IfC of {test : exprC; thn : exprC; els : exprC}
    | LamC of {params : string list; body : exprC}
    | AppC of {f : exprC; args : exprC list}

(* Values *)
type value = 
    | NumV of {n : float}
    | BoolV of {b : bool}
    | StrV of {s : string}
    | ClosV of {params : string list; body : exprC; env : env}
    | PrimV of {op : string}

(* Environment *)
and binding = {name : string; v : value}
and env = binding list

(* lookup *)
(* extend *)





(* 
type sexp =
  | Atom of string
  | List of sexp list (** Nested list. *)
*)


(* Test Cases *)
let () = assert (NumC { n = 3.0 } = NumC { n = 3.0 })