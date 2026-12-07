(* Expressions *)
type ExprC = NumC | IdC | StrC | IfC | LamC | AppC
type NumC = {n: real;};;
type IdC = {x: symbol;};;
type StrC = {s: string;};;
type IfC = {test: ExprC; then: ExprC; else: ExprC;};;
type LamC = {params: symbol list; body: ExprC;};;
type AppC = {f: ExprC; args: Exprc list};;
