(* # require "sexplib";;
# open Sexplib;; *)
(* open OUnit2 *)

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
let rec lookup (x : string) (env : env) : value =
    match env with
    | [] -> failwith ("unbound identifier: " ^ x)
    | {name; v} :: rest -> if name = x then v else lookup x rest

(* extend *)
let extend (x : binding) (env : env) : env =
    x :: env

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

(* serialize *)
let serialize (v : value) : string =
    match v with
    | NumV {n} -> string_of_float n
    | BoolV {b} -> string_of_bool b
    | StrV {s} -> "\"" ^ s ^ "\""
    | ClosV {params; body; env} -> "#<closure>"
    | PrimV {op} -> "#<primop>"

(* sexp *)
type sexp =
  | SNum of float
  | SSym of string
  | SStr of string
  | SList of sexp list

(* string_of_sexp *)
let rec string_of_sexp (s : sexp) : string =
    match s with
    | SNum n -> Printf.sprintf "%g" n
    | SSym s -> s
    | SStr s -> Printf.sprintf "%S" s
    | SList xs ->
        "{" ^ String.concat " " (List.map string_of_sexp xs) ^ "}"

(* arith *)
let arith (op : string) (l : value) (r : value) : value = 
    match l, r with 
    | NumV {n = x}, NumV {n = y} -> 
        (match op with
        | "+" -> NumV {n = x +. y}
        | "-" -> NumV {n = x -. y}
        | "*" -> NumV {n = x *. y}
        | "/" -> if y = 0.0 then failwith "DRMG: division by zero" else NumV {n = x /. y}
        | "<=" -> BoolV {b = x <= y}
        | _ -> failwith "DRMG: unknown operator")
    | _, _ -> failwith "DRMG: expects two numbers"

(* substring *)
let drmg_substring (s : value) (start : value) (ending : value) : value =
    match s, start, ending with
    | StrV {s}, NumV {n = start}, NumV {n = ending} ->
        let start_int = int_of_float start in
        let ending_int = int_of_float ending in
        if start_int < 0 || ending_int < 0 || start_int > ending_int || ending_int > String.length s then
            failwith "DRMG: substring out of bounds"
        else
            StrV {s = String.sub s start_int (ending_int - start_int)}
    | _, _, _ -> failwith "DRMG: expects a string and two numbers"


(* strlen *)
let drmg_strlen (s : value) : value =
    match s with
    | StrV {s} -> NumV {n = float_of_int (String.length s)}
    |_ -> failwith "DRMG: expects a string"

(* equal *)
let drmg_equal (a : value) (b : value) : bool = 
    match a, b with 
    | NumV {n = x}, NumV {n = y} -> x = y
    | BoolV {b = x}, BoolV {b = y} -> x = y
    | StrV {s = x}, StrV {s = y} -> x = y
    | _, _ -> false

(* error *)
let drmg_error (v : value) : value =
    let msg = serialize v in failwith ("DRMG: user-error: " ^ msg)


(* check_dups *)
let rec check_dups (names : string list) (whole : sexp) : unit =
    match names with
    | [] -> ()
    | first :: rest when List.mem first rest ->
        failwith
        (Printf.sprintf
        "DRMG: duplicate identifier %s in %s"
        first (string_of_sexp whole))
    | _ :: rest ->
        check_dups rest whole


(* --- Tests --- *)    

(* Expression Test Cases *)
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
            AppC { f = NumC { n = 3.0 }; args = [IdC { x = "a" }; IdC { x = "b"}; IdC { x = "c" }]});

(* Values *)
    assert (NumV { n = 6.0 } = NumV { n = 6.0 });
    assert (BoolV { b = true } = BoolV { b = true});
    assert (StrV { s = "def"} = StrV { s = "def"});
    assert (ClosV { params = ["de";"ef";"fg"]; body = NumC { n = 6.0 }; env = [{ name = "Tom"; v = NumV { n = 40.0 }}; {name = "Jerry"; v = NumV { n = 30.0 }}]} =
            ClosV { params = ["de";"ef";"fg"]; body = NumC { n = 6.0 }; env = [{ name = "Tom"; v = NumV { n = 40.0 }}; {name = "Jerry"; v = NumV { n = 30.0 }}]});
    assert (PrimV { op = "test"} = PrimV { op = "test"});
(* Lookup and Extend Test Cases *)
    assert (lookup "x" [{name = "x"; v = NumV { n = 3.0 }}; {name = "y"; v = NumV { n = 4.0 }}] = NumV { n = 3.0 });
    assert (lookup "y" [{name = "x"; v = NumV { n = 3.0 }}; {name = "y"; v = NumV { n = 4.0 }}] = NumV { n = 4.0 });
    assert (extend {name = "z"; v = NumV { n = 5.0 }} [{name = "x"; v = NumV { n = 3.0 }}; {name = "y"; v = NumV { n = 4.0 }}] = [{name = "z"; v = NumV { n = 5.0 }}; {name = "x"; v = NumV { n = 3.0 }}; {name = "y"; v = NumV { n = 4.0 }}]);

(* arith and <= *)
    assert (arith "+" (NumV {n = 1.}) (NumV {n = 2.}) = NumV {n = 3.});
    assert (arith "-" (NumV {n = 3.}) (NumV {n = 1.}) = NumV {n = 2.});
    assert (arith "*" (NumV {n = 2.}) (NumV {n = 2.}) = NumV {n = 4.});
    assert (arith "/" (NumV {n = 4.}) (NumV {n = 2.}) = NumV {n = 2.});

    assert (try ignore (arith "+" (StrV {s = "a"}) (NumV {n = 1.})); false
            with Failure msg -> msg = "DRMG: expects two numbers");
    assert (try ignore (arith "/" (NumV {n = 4.}) (NumV {n = 0.})); false
            with Failure msg -> msg = "DRMG: division by zero");
    assert (try ignore (arith "~" (NumV {n = 2.}) (NumV {n = 4.})); false
            with Failure msg -> msg = "DRMG: unknown operator");

(* equal *)
    assert (drmg_equal (NumV {n = 1.}) (NumV {n = 1.}) = true);
    assert (drmg_equal (NumV {n = 1.}) (NumV {n = 2.}) = false);
    assert (drmg_equal (NumV {n = 1.}) (StrV {s = "a"}) = false);

(* Serialize Test Cases *)
    assert (serialize (NumV { n = 10.0 }) = "10.");
    assert (serialize (BoolV { b = true }) = "true");
    assert (serialize (StrV { s = "hello" }) = "\"hello\"");
    assert (serialize (ClosV { params = ["x"]; body = NumC { n = 3.0 }; env = [] }) = "#<closure>");
    assert (serialize (PrimV { op = "+" }) = "#<primop>");

(* strlen Test Cases *)
assert (drmg_strlen (StrV { s = "hello" }) = NumV { n = 5.0 });
assert (drmg_strlen (StrV { s = "xd" }) = NumV { n = 2.0 });
assert (drmg_strlen (StrV { s = "" }) = NumV { n = 0.0 });

(* substring Test Cases *)
assert (drmg_substring (StrV { s = "hello" }) (NumV { n = 1.0 }) (NumV { n = 3.0 }) = StrV { s = "el" });
assert (drmg_substring (StrV { s = "got your nose" }) (NumV { n = 9.0 }) (NumV { n = 13.0 }) = StrV { s = "nose" });
assert (drmg_substring (StrV { s = "We got OCaml Assignment 4 after GTA VI" }) (NumV { n = 32.0 }) (NumV { n = 35.0 }) = StrV { s = "GTA" });

(* equal Test Cases *)

(* Error Test Cases *)
(* Needs OUint2 for testing *)
(* assert_raises (drmg_error (NumV { n = 3.0 }) = failwith "DRMG: user-error: 3.0");
assert (drmg_error (BoolV { b = true }) = failwith "DRMG: user-error: true");
assert (drmg_error (BoolV { b = false }) = failwith "DRMG: user-error: false");
assert (drmg_error (StrV { s = "got your nose"} ) = failwith "DRMG: user-error: \"got your nose\"");
assert (drmg_error (ClosV { params = ["x"]; body = NumC { n = 3.0 }; env = [] }) = failwith "DRMG: user-error: #<closure>");
assert (drmg_error (PrimV { op = "+" }) = failwith "DRMG: user-error: #<primop>"); *)

(* string_of_sexp test cases *)
assert (string_of_sexp (SNum 5.0) = "5");
assert (string_of_sexp (SNum (-10.0)) = "-10");
assert (string_of_sexp (SSym "x") = "x");
assert (string_of_sexp (SStr "hello") = "\"hello\"");
assert (string_of_sexp (SStr "") = "\"\"");
assert (string_of_sexp (SList []) = "{}");
assert (string_of_sexp (SList [SNum 5.0]) = "{5}");

(* check_dups Test Cases*)
assert (check_dups [] (SList []) = ());
assert (check_dups ["x"] (SSym "x") = ());
assert (check_dups ["x"; "y"; "z"]
        (SList [SSym "x"; SSym "y"; SSym "z"]) = ());
(*assert_raises (Failure "DRMG: duplicate identifier x")
        (fun () ->
            check_dups ["x"; "x"]
                (SList [SSym "x"; SSym "x"])); *)