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

(* top environment *)
let top_env : env =
    [{name = "true"; v = BoolV {b = true }};
    {name = "false"; v = BoolV {b = false }};
    {name = "+"; v = PrimV {op = "+"}};
    {name = "-"; v = PrimV {op = "-"}};
    {name = "*"; v = PrimV {op = "*"}};
    {name = "/"; v = PrimV {op = "/"}};
    {name = "<="; v = PrimV {op = "<="}};
    {name = "equal?"; v = PrimV {op = "equal?"}};
    {name = "substring"; v = PrimV {op = "substring"}};
    {name = "strlen"; v = PrimV {op = "strlen"}};
    {name = "error"; v = PrimV {op = "error"}}]




(* 
type sexp =
  | Atom of string
  | List of sexp list (** Nested list. *)
*)



(* arith *)
let arith (op : string) (l : value) (r : value) : value = 
    match l, r with 
    | [NumV {n = x}; NumV {n = y}] -> 
        match op with
        | "+" -> NumV {n = x +. y}
        | "-" -> NumV {n = x -. y}
        | "*" -> NumV {n = x *. y}
        | "/" -> if y = 0.0 then failwith "DRMG: division by zero" else NumV {n = x /. y}
        | _ -> BoolV {n = x <= b}
    | _, _ -> failwith "DRMG: expects two numbers"


(* 
match a, b with
| pattern1, pattern2 -> result1
| pattern3, pattern4 -> result2
| …, …-> result3

*)


(* Test Cases *)
let () = 
    assert (NumC { n = 3.0 } = NumC { n = 3.0 });
    assert (IdC { x = "a" } = IdC { x = "a" });
    assert (StrC { s = "abc" } = StrC { s = "abc" });
    assert (IfC { test = NumC { n = 3.0 }; 
                thn = IdC { x = "a" }; 
                els = StrC { s = "abc" }} = IfC { test = NumC { n = 3.0 }; 
                thn = IdC { x = "a" }; els = StrC { s = "abc" }})
