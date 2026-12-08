open Sexplib
open OUnit2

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

(* look up a variable in the env from front to back and return the value and error if x is unbound *)
let rec lookup (x : string) (env : env) : value =
    match env with
    | [] -> failwith ("unbound identifier: " ^ x)
    | {name; v} :: rest -> if name = x then v else lookup x rest

(* return env with new binding added to the front *)
let extend (x : binding) (env : env) : env =
    x :: env

(* return env with each x in xs bound to the matching v in vs, added to the front of the env *)
let extend_star (names : string list) (vals : value list) (env : env) : env =
    List.map2 (fun name v -> {name; v}) names vals @ env

(* the environment every program starts in *)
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

(* accept any DRMG4 value v and return a string *)
let serialize (v : value) : string =
    match v with
    | NumV {n} -> string_of_float n
    | BoolV {b} -> string_of_bool b
    | StrV {s} -> "\"" ^ s ^ "\""
    | ClosV _ -> "#<closure>"
    | PrimV _ -> "#<primop>"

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

(* apply bin primitive op to l and r and error if either isn't a number or on div by zero *)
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

(* return substring from start and end values*)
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


(* return len of strings *)
let drmg_strlen (s : value) : value =
    match s with
    | StrV {s} -> NumV {n = float_of_int (String.length s)}
    |_ -> failwith "DRMG: expects a string"

(* return true if a and b are both numbers, booleans, or strings with same value and false otherwise *)
let drmg_equal (a : value) (b : value) : bool = 
    match a, b with 
    | NumV {n = x}, NumV {n = y} -> x = y
    | BoolV {b = x}, BoolV {b = y} -> x = y
    | StrV {s = x}, StrV {s = y} -> x = y
    | _, _ -> false

(* error *)
let drmg_error (v : value) : value =
    let msg = serialize v in failwith ("DRMG: user-error: " ^ msg)

(* apply the primitive named op to args and error on wrong number or kinds of args *)
let apply_prim (op : string) (args : value list) : value =
    match op, args with
    | ("+" | "-" | "*" | "/" | "<="), [l; r] -> arith op l r
    | "equal?", [l; r] -> BoolV {b = drmg_equal l r}
    | "strlen", [s] -> drmg_strlen s
    | "substring", [s; a; b] -> drmg_substring s a b
    | "error", [v] -> drmg_error v
    | _, _ -> failwith ("DRMG: wrong number of arguments to " ^ op)

(* words that can't be used for identifier *)
let reserved_words = ["if"; "="; "local"; "%"; "->"; "in"]

(* return true if s is allowed for identifier *)
let valid_id (s : string) : bool =
    not (List.mem s reserved_words)

(* return true if lst has any element that appears more than once *)
let rec has_duplicates (lst : string list) : bool =
    match lst with
    | [] -> false
    | first :: rest -> List.mem first rest || has_duplicates rest

(* return list of names unchanged if they're all valid and distinct otherwise signal error *)
let check_names (names : string list) (s : sexp) : string list =
    if not (List.for_all valid_id names) then
        failwith ("DRMG: reserved word used as a name in " ^ string_of_sexp s)
    else if has_duplicates names then
        failwith ("DRMG: duplicate name in " ^ string_of_sexp s)
    else names

(* return an expression parsed from a sexp *)
let rec parse (s : sexp) : exprC =
    match s with
    | SNum n -> NumC {n}
    | SSym x when valid_id x -> IdC {x}
    | SStr s -> StrC {s}
    | SList [SSym "if"; test; thn; els] ->
        IfC {
            test = parse test;
            thn = parse thn;
            els = parse els
        }
    | SList (SSym "local" :: items) ->
        parse_local items s
<<<<<<< HEAD
    | SList (SSym "%" :: items) ->
        parse_lambda items s
=======
>>>>>>> 4142436 (Quick fix)
    | SList (f :: args) ->
        AppC {
            f = parse f;
            args = List.map parse args
        }
    | _ ->
        failwith ("DRMG: can't parse " ^ string_of_sexp s)

(* parse local bindings and desugar them into function application, signaling an error, 
   for malformed bindings of invalid identifiers *)
and parse_local (items : sexp list) (whole : sexp) : exprC =
    match List.rev items with
    | body :: SSym "in" :: rev_bindings ->
        let bindings = List.rev rev_bindings in
        let names, expressions =
        List.split
        (List.map
            (fun binding ->
                match binding with
                | SList [SSym name; SSym "="; expr] -> 
                    (name, expr)
                | _ ->
                    failwith
                    ("DRMG: malformed local binding in "
                    ^ string_of_sexp whole))
            bindings)
        in let params = check_names names whole in
        AppC {
            f = LamC {params; body = parse body};
            args = List.map parse expressions
        }
    | _ ->
        failwith ("DRMG: malformed local expression "
                    ^ string_of_sexp whole)
(* parse a % expression into a LamC *)
and parse_lambda (items : sexp list) (whole : sexp) : exprC =
    match List.rev items with
    | body :: SSym "->" :: rev_params ->
        let names =
            List.map
                (fun p ->
                    match p with
                    | SSym name -> name
                    | _ -> failwith ("DRMG: malformed % expression " ^ string_of_sexp whole))
                (List.rev rev_params)
        in
        LamC {params = check_names names whole; body = parse body}
    | _ ->
        failwith ("DRMG: malformed % expression " ^ string_of_sexp whole)

(* return the value of expression e and look up vars in env *)
let rec interp (e : exprC) (env : env) : value =
    match e with
    | NumC {n} -> NumV {n}
    | StrC {s} -> StrV {s}
    | IdC {x} -> lookup x env
    | LamC {params; body} -> ClosV {params; body; env}
    | IfC {test; thn; els} -> 
        (match interp test env with 
        | BoolV {b = true} -> interp thn env
        | BoolV {b = false} -> interp els env
        | v -> failwith ("DRMG: if test must be a boolean, got " ^ serialize v))
    | AppC {f; args} ->
        let fv = interp f env in
        let argvs = List.map (fun a -> interp a env) args in
        (match fv with
        | ClosV {params; body; env = clo_env} ->
            if List.length params = List.length argvs
                then interp body (extend_star params argvs clo_env)
                else failwith (Printf.sprintf "DRMG: function expects %d argument(s) but got %d" (List.length params) (List.length argvs))
        | PrimV {op} -> apply_prim op argvs
        | v -> failwith ("DRMG: can't apply a non-function: " ^ serialize v))

(* parse and interpret the program s and returns its serialized value *)
let top_interp (s : sexp) : string =
    serialize (interp (parse s) top_env)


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

(* extend_star Test Cases *)
    assert (extend_star ["a"; "b"] [NumV { n = 1.0 }; NumV { n = 2.0 }] [{name = "x"; v = NumV { n = 3.0 }}; {name = "y"; v = NumV { n = 4.0 }}] =
            [{name = "a"; v = NumV { n = 1.0 }}; {name = "b"; v = NumV { n = 2.0 }}; {name = "x"; v = NumV { n = 3.0 }}; {name = "y"; v = NumV { n = 4.0 }}]);
    assert (extend_star [] [] [{name = "x"; v = NumV { n = 3.0 }}; {name = "y"; v = NumV { n = 4.0 }}] =
            [{name = "x"; v = NumV { n = 3.0 }}; {name = "y"; v = NumV { n = 4.0 }}]);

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

(* equal Test Cases *)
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

(* Error Test Cases *)
assert_raises (Failure "DRMG: user-error: 3.0") (fun () -> (drmg_error (NumV { n = 3.0 }) = failwith "DRMG: user-error: 3.0"));
assert_raises (Failure "DRMG: user-error: true") (fun () -> (drmg_error (BoolV { b = true }) = failwith "DRMG: user-error: true"));
assert_raises (Failure "DRMG: user-error: false") (fun () -> (drmg_error (BoolV { b = false }) = failwith "DRMG: user-error: false"));
assert_raises (Failure "DRMG: user-error: \"got your nose\"") (fun () -> (drmg_error (StrV { s = "got your nose"} ) = failwith "DRMG: user-error: \"got your nose\""));
assert_raises (Failure "DRMG: user-error: #<closure>") (fun () -> (drmg_error (ClosV { params = ["x"]; body = NumC { n = 3.0 }; env = [] }) = failwith "DRMG: user-error: #<closure>"));
assert_raises (Failure "DRMG: user-error: #<primop>") (fun () -> (drmg_error (PrimV { op = "+" }) = failwith "DRMG: user-error: #<primop>"));

(* string_of_sexp test cases *)
assert (string_of_sexp (SNum 5.0) = "5");
assert (string_of_sexp (SNum (-10.0)) = "-10");
assert (string_of_sexp (SSym "x") = "x");
assert (string_of_sexp (SStr "hello") = "\"hello\"");
assert (string_of_sexp (SStr "") = "\"\"");
assert (string_of_sexp (SList []) = "{}");
assert (string_of_sexp (SList [SNum 5.0]) = "{5}");

(* parse Test Cases *)
assert (parse (SNum 5.0) = NumC { n = 5.0 });
assert (parse (SSym "x") = IdC { x = "x" });
assert (parse (SStr "hello") = StrC { s = "hello" });
assert (parse (SList [SSym "if"; SNum 1.0; SSym "x"; SSym "y"]) = IfC { test = NumC { n = 1.0 }; thn = IdC { x = "x" }; els = IdC { x = "y" }});
assert (parse (SList [SSym "if"; SNum 1.0; SStr "hello"; SStr "world"]) = IfC { test = NumC { n = 1.0 }; thn = StrC { s = "hello" }; els = StrC { s = "world" }});
assert (parse (SList [SSym "{"; SSym "%"; SList [SSym "x"]; SSym "->"; SNum 1.0; SSym "}"]) = LamC { params = ["x"]; body = NumC { n = 1.0 }});
assert (parse (SList [SSym "{"; SSym "%"; SList [SSym "x"]; SSym "->"; SSym "x"; SSym "}"]) = LamC { params = ["x"]; body = IdC { x = "x"}});
assert (parse (SList [SSym "{"; SSym "%"; SList [SSym "x"; SSym "y"]; SSym "->"; SNum 1.0; SSym "}"]) = LamC { params = ["x"; "y"]; body = NumC { n = 1.0 }});

(* interp Test Cases *)
assert (interp (NumC { n = 3.0 }) top_env = NumV { n = 3.0 });
assert (interp (StrC { s = "abc" }) top_env = StrV { s = "abc" });
assert (interp (IdC { x = "true" }) top_env = BoolV { b = true });
assert (interp (LamC { params = ["x"]; body = IdC { x = "x" }}) top_env =
        ClosV { params = ["x"]; body = IdC { x = "x" }; env = top_env });
assert (interp (IfC { test = IdC { x = "true" }; thn = NumC { n = 1.0 }; els = NumC { n = 2.0 }}) top_env =
        NumV { n = 1.0 });
assert (interp (AppC { f = LamC { params = ["x"]; body = IdC { x = "x" }}; args = [NumC { n = 3.0 }]}) top_env =
        NumV { n = 3.0 });

(* valid id *)
    assert (valid_id "x" = true);
    assert (valid_id "+" = true);
    assert (valid_id "equal?" = true);
    assert (valid_id "if" = false);
    assert (valid_id "=" = false);
    assert (valid_id "local" = false);
    assert (valid_id "%" = false);
    assert (valid_id "->" = false);
    assert (valid_id "in" = false);

(* has_duplicates *)
    assert (has_duplicates [] = false);
    assert (has_duplicates ["x"] = false);
    assert (has_duplicates ["x"; "y"; "z"] = false);
    assert (has_duplicates ["x"; "y"; "x"] = true);
    assert (has_duplicates ["a"; "a"] = true);

(* parse_local Test Cases *)
(* One binding *)
assert (parse (SList [SSym "local";
        SList [SSym "x"; SSym "="; SNum 5.0];
        SSym "in";
        SSym "x" ]) =
    AppC {
        f = LamC {params = ["x"]; body = IdC {x = "x"}};
        args = [NumC {n = 5.0}]
    }
);
(* Multiple bindings *)
assert (
    parse (SList [
        SSym "local";
        SList [SSym "x"; SSym "="; SNum 5.0];
        SList [SSym "y"; SSym "="; SNum 10.0];
        SSym "in";
        SSym "y" ]) =
    AppC {
        f = LamC {params = ["x"; "y"]; body = IdC {x = "y"}};
        args = [NumC {n = 5.0}; NumC {n = 10.0}]
    }
);
(* No bindings *)
assert (
    parse (SList [
        SSym "local";
        SSym "in";
        SNum 5.0
    ]) =
    AppC {
        f = LamC {params = []; body = NumC {n = 5.0}};
        args = []
    }
);