#use "topfind";;
#require "sexplib";;
open Sexplib;;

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
let rec lookup (x : string) (env : env) : value =
    match env with
    | [] -> failwith ("unbound identifier: " ^ x)
    | {name; v} :: rest -> if name = x then v else lookup x rest




(* 
type sexp =
  | Atom of string
  | List of sexp list (** Nested list. *)
*)


(* Test Cases *)
let () = 
    assert (NumC { n = 3.0 } = NumC { n = 3.0 });
    assert (IdC { x = "a" } = IdC { x = "a" });
    assert (StrC { s = "abc" } = StrC { s = "abc" });
    assert (IfC { test = NumC { n = 3.0 }; 
                thn = IdC { x = "a" }; 
                els = StrC { s = "abc" }} = IfC { test = NumC { n = 3.0 }; 
                thn = IdC { x = "a" }; els = StrC { s = "abc" }});
    assert (LamC { params = ["ab";"cd"]; body = IdC { x = "a"}} = 
            LamC {params = ["ab";"cd"]; body = IdC { x = "a"}});
    assert (AppC { f = NumC { n = 3.0 }; args = [IdC { x = "a" }; IdC { x = "b" }; IdC { x = "c" }]} =
            AppC { f = NumC { n = 3.0 }; args = [IdC { x = "a" }; IdC { x = "b"}; IdC { x = "c" }]})
