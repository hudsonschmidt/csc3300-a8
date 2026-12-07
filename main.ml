(* Expressions *)
type exprC = 
    | NumC of {n : float}
    | IdC of {x : string}
    | StrC of {s : string}
    | IfC of {test : exprC; thn : exprC; els : exprC}
    | LamC of {params : string list; body : exprC}
    | AppC of {f : exprC; args : exprC list}
