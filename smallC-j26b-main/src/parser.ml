open SmallCTypes
open Utils
open TokenTypes

(* Parsing helpers (you don't need to modify these) *)

(* Return types for parse_stmt and parse_expr *)
type stmt_result = token list * stmt
type expr_result = token list * expr

(* Return the next token in the token list, throwing an error if the list is empty *)
let lookahead (toks : token list) : token =
  match toks with
  | [] -> raise (InvalidInputException "No more tokens")
  | h::_ -> h

(* Matches the next token in the list, throwing an error if it doesn't match the given token *)
let match_token (toks : token list) (tok : token) : token list =
  match toks with
  | [] -> raise (InvalidInputException(string_of_token tok))
  | h::t when h = tok -> t
  | h::_ -> raise (InvalidInputException(
      Printf.sprintf "Expected %s from input %s, got %s"
        (string_of_token tok)
        (string_of_list string_of_token toks)
        (string_of_token h)
    ))

(* Parsing (TODO: implement your code below) *)

let rec parse_expr toks : expr_result =
  let (t, exp) = parse_Or toks in (t, exp) 

  and parse_Or toks = let (t, a) = parse_And toks in
  (match lookahead t with Tok_Or -> let t' = match_token t Tok_Or in 
                                              let (t'', o) = parse_Or t' in 
                                                (t'', Or(a, o))
                              | _ -> (t, a)
                      )
  and parse_And toks = let (t, e) = parse_Equality toks in 
    (match lookahead t with 
      Tok_And -> let t' = match_token t Tok_And in
        let (t'', a) = parse_And t' in 
    (t'', And(e,a))
    | _ -> (t, e)
    )

  and parse_Equality toks = let (t, r) = parse_Relational toks in 
    (match lookahead t with 
      Tok_Equal -> let t' = match_token t Tok_Equal in 
        let (t'', e) = parse_Equality t' in (t'', Equal(r, e))
      | Tok_NotEqual -> let t' = match_token t Tok_NotEqual in 
        let (t'', e) = parse_Equality t' in (t'', NotEqual(r, e))
        | _ -> (t, r)
        )

  and parse_Relational toks = let (t, a) = parse_Additive toks in 
    (match lookahead t with
      Tok_Greater -> let t' = match_token t Tok_Greater in 
                          let (t'', r) = parse_Relational t' in
                          (t'', Greater(a, r))
    | Tok_Less -> let t' = match_token t Tok_Less in 
                          let (t'', r) = parse_Relational t' in
                          (t'', Less(a, r))
    | Tok_GreaterEqual -> let t' = match_token t Tok_GreaterEqual in 
                          let (t'', r) = parse_Relational t' in
                          (t'', GreaterEqual(a, r))
    | Tok_LessEqual -> let t' = match_token t Tok_LessEqual in 
                          let (t'', r) = parse_Relational t' in
                          (t'', LessEqual(a, r))
    | _ -> (t, a)
    )
  
  and parse_Additive toks = let (t, m) = parse_Multiplicative toks in 
    (match lookahead t with 
      Tok_Add -> let t' = match_token t Tok_Add in
                          let (t'', a) = parse_Additive t' in 
                          (t'', Add(m, a))
    | Tok_Sub -> let t' = match_token t Tok_Sub in
                          let (t'', a) = parse_Additive t' in 
                          (t'', Sub(m, a))
    | _ -> (t, m)
    )
  
  and parse_Multiplicative toks = let (t, c) = parse_Power toks in 
  (match lookahead t with 
   Tok_Mult -> let t' = match_token t Tok_Mult in 
                        let (t'', m) = parse_Multiplicative t' in 
                        (t'', Mult(c, m))
  | Tok_Div -> let t' = match_token t Tok_Div in 
                        let (t'', m) = parse_Multiplicative t' in 
                            (t'', Div(c, m))
  | _ -> (t, c)  
  )

  and parse_Power toks = let (t, u) = parse_Unary toks in 
  (match lookahead t with 
  Tok_Pow -> let t' = match_token t Tok_Pow in 
                      let (t'', c) = parse_Power t' in 
                      (t'', Pow(u, c)) 
  | _ -> (t, u)
  )

and parse_Unary toks = (
  match lookahead toks with 
  Tok_Not -> let t = match_token toks Tok_Not in 
                      let (t', u) = parse_Unary t in 
                      (t', Not(u))
| _ -> let (t, a) = parse_Primary toks in (t, a)
)

and parse_Primary toks = 
(match lookahead toks with
  (Tok_Int(x)) -> let t = match_token toks (Tok_Int(x)) in (t, Int(x))
| (Tok_Bool(x)) -> let t = match_token toks (Tok_Bool(x)) in (t, Bool(x))
| (Tok_ID(x)) -> let t = match_token toks (Tok_ID(x)) in (t, ID(x))
| Tok_LParen -> let t = match_token toks Tok_LParen in 
                        let (t', e) = parse_Or t in
                        let t'' = match_token t' Tok_RParen in 
                        (t'', e)
| _ -> raise (InvalidInputException "Parsing error")
)

let rec parse_stmt toks : stmt_result =
  match lookahead toks with Tok_Int_Type | Tok_Bool_Type | Tok_ID(_) | Tok_Print | Tok_If | Tok_For | Tok_While -> 
    let (t1, s1) = parse_StmtOptions toks in 
    let (t2, s2) = parse_stmt t1 in 
    (t2, Seq(s1, s2))
  | EOF -> (toks, NoOp)
  | Tok_RBrace -> (toks, NoOp)
  | _ -> raise (InvalidInputException "Invalid statement")

(* and parse_Stmt toks = 
  (match lookahead toks with
    EOF -> (toks, NoOp)
    | _ -> parse_StmtOptions toks
    ) *)

and parse_StmtOptions toks =
  (match lookahead toks with
    Tok_Int_Type | Tok_Bool_Type -> let (t', stmt) = parse_DeclareStmt toks in
                          (t', stmt)
  | Tok_ID _ -> let (t', stmt) = parse_AssignStmt toks in
                (t', stmt)
  | Tok_Print -> let (t', stmt) = parse_PrintStmt toks in
                  (t', stmt)
  | Tok_If -> let (t', stmt) = parse_IfStmt toks in
              (t', stmt)
  | Tok_For -> let (t', stmt) = parse_ForStmt toks in
               (t', stmt)
  | Tok_While -> let (t', stmt) = parse_WhileStmt toks in
                 (t', stmt)
  | EOF -> (toks, NoOp) (* Empty statement, ends the sequence *)
  | _ -> raise (InvalidInputException "parsing error")
  )

(* and parse_Seq toks stmt =
  match lookahead toks with
  | EOF -> (toks, Seq(stmt, NoOp))  (* If no semicolon, return the current statement *)
  | _ -> let (t', next_stmt) = parse_stmt toks in
      (t', (Seq(stmt, next_stmt)))  (* Combine the current statement with the next one in sequence *) *)

and parse_DeclareStmt toks = 
  match lookahead toks with
  | Tok_Int_Type -> let t' = match_token toks Tok_Int_Type in
               (match lookahead t' with
                | Tok_ID(x) -> let t'' = match_token t' (Tok_ID(x)) in
                               let t''' = match_token t'' Tok_Semi in
                               (t''', Declare(Int_Type, x))
                | _ -> raise (InvalidInputException "Expected identifier after 'int'"))
  | Tok_Bool_Type -> let t' = match_token toks Tok_Bool_Type in
                (match lookahead t' with
                 | Tok_ID(x) -> let t'' = match_token t' (Tok_ID(x)) in
                                let t''' = match_token t'' Tok_Semi in
                                (t''', Declare(Bool_Type, x))
                 | _ -> raise (InvalidInputException "Expected identifier after 'bool'"))
  | _ -> raise (InvalidInputException "Expected 'int' or 'bool' for declare statement")

and parse_AssignStmt toks = 
  match lookahead toks with
  | Tok_ID(x) -> let t' = match_token toks (Tok_ID(x)) in
                 let t'' = match_token t' Tok_Assign in
                 let (t''', e) = parse_expr t'' in
                 let t'''' = match_token t''' Tok_Semi in
                 (t'''', Assign(x, e))
  | _ -> raise (InvalidInputException "Expected identifier for assignment statement")

and parse_PrintStmt toks = 
  let t' = match_token toks Tok_Print in
  let t'' = match_token t' Tok_LParen in
  let (t''', e) = parse_expr t'' in
  let t'''' = match_token t''' Tok_RParen in
  let t''''' = match_token t'''' Tok_Semi in
  (t''''' , Print(e))

and parse_IfStmt toks = 
  let t' = match_token toks Tok_If in
  let t'' = match_token t' Tok_LParen in
  let (t''', e) = parse_expr t'' in
  let t'''' = match_token t''' Tok_RParen in
  let t''''' = match_token t'''' Tok_LBrace in
  let (t'''''', s1) = parse_stmt t''''' in
  let t''''''' = match_token t'''''' Tok_RBrace in
  match lookahead t''''''' with
  | Tok_Else -> let t'''''''' = match_token t''''''' Tok_Else in
                let t''''''''' = match_token t'''''''' Tok_LBrace in
                let (t''''''''', s2) = parse_stmt t''''''''' in
                let t'''''''''' = match_token t''''''''' Tok_RBrace in
                (t'''''''''' , If(e, s1, s2))
  | _ -> (t''''''' , If(e, s1, NoOp))

and parse_ForStmt toks = 
  let t' = match_token toks Tok_For in
  let t'' = match_token t' Tok_LParen in
  (match lookahead t'' with
   | Tok_ID(x) -> let t''' = match_token t'' (Tok_ID(x)) in
                  let t'''' = match_token t''' Tok_From in
                  let (t''''', e1) = parse_expr t'''' in
                  let t'''''' = match_token t''''' Tok_To in
                  let (t''''''', e2) = parse_expr t'''''' in
                  let t'''''''' = match_token t''''''' Tok_RParen in
                  let t''''''''' = match_token t'''''''' Tok_LBrace in
                  let (t''''''''', s) = parse_stmt t''''''''' in
                  let t'''''''''' = match_token t''''''''' Tok_RBrace in
                  (t'''''''''' , For(x, e1, e2, s))
   | _ -> raise (InvalidInputException "Expected 'ID from' in for statement"))

and parse_WhileStmt toks = 
  let t' = match_token toks Tok_While in
  let t'' = match_token t' Tok_LParen in
  let (t''', e) = parse_expr t'' in
  let t'''' = match_token t''' Tok_RParen in
  let t''''' = match_token t'''' Tok_LBrace in
  let (t''''', s) = parse_stmt t''''' in
  let t'''''' = match_token t''''' Tok_RBrace in
  (t'''''' , While(e, s))

let parse_main toks : stmt =
  let ensure_eof toks =
    match lookahead toks with
    | EOF -> ()
    | _ -> raise (InvalidInputException "Extra tokens after main function")
  in

  (* Parse the main function header *)
  match toks with
  | Tok_Int_Type :: Tok_Main :: Tok_LParen :: Tok_RParen :: Tok_LBrace :: rest ->
      (* Successfully parsed "int main() {" and now we can parse the body *)
      let (t', stmt_body) = parse_stmt rest in
      let t'' = match_token t' Tok_RBrace in  (* Expect the closing brace of main function *)
      let _ = ensure_eof t'' in  (* Ensure EOF after the function body *)
      stmt_body  (* Return the body of the main function *)

  | _ -> raise (InvalidInputException "Main function declaration not found or malformed")