open SmallCTypes
open Utils
open TokenTypes

exception TypeError of string
exception DeclareError of string
exception DivByZeroError

let rec lookup env var =
  match env with
  | [] -> raise (DeclareError ("Declare Error"))
  | (name, value) :: rest ->
      if name = var then value
      else lookup rest var


let rec eval_expr env t = match t with
  Int(x) -> Int_Val(x)
| Bool(x) -> Bool_Val(x)
| ID(x) -> lookup env x
| Add(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with Int_Val (x1), Int_Val (x2) -> Int_Val(x1+x2) | _, _ -> raise (TypeError "Expected type int"))
| Sub(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with Int_Val (x1), Int_Val (x2) -> Int_Val(x1-x2) | _, _ -> raise (TypeError "Expected type int"))
| Mult(e1, e2) -> let exp1 = eval_expr env e1 in 
                  let exp2 = eval_expr env e2 in 
                  (match exp1, exp2 with Int_Val (x1), Int_Val (x2) -> Int_Val(x1*x2) | _, _ -> raise (TypeError "Expected type int"))
| Div(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with Int_Val x1, Int_Val x2 -> if x2 = 0 then raise DivByZeroError else Int_Val(x1/x2) | _, _ -> raise (TypeError "Expected type int"))
| Pow(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with Int_Val x1, Int_Val x2 -> Int_Val(int_of_float ((float)x1**(float)x2)) | _, _ -> raise (TypeError "Expected type int"))

| And(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with 
                    Bool_Val(x1), Bool_Val(x2) -> Bool_Val(x1 && x2)
                    | _, _ -> raise (TypeError "Expected type bool"))
  
| Or(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with 
                      Bool_Val(x1), Bool_Val(x2) -> Bool_Val(x1 || x2)
                      | _, _ -> raise (TypeError "Expected type bool"))
  
| Not e -> let exp = eval_expr env e in 
                  (match exp with
                  Bool_Val(x) -> Bool_Val(not x) 
                  | _ -> raise (TypeError "Expected type bool"))
  
| Greater(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with 
                        Int_Val(x1), Int_Val(x2) -> Bool_Val(x1 > x2)
                        | _, _ -> raise (TypeError "Expected type int"))
| Less(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with 
                        Int_Val(x1), Int_Val(x2) -> Bool_Val(x1 < x2)
                        | _, _ -> raise (TypeError "Expected type int"))
| GreaterEqual(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with 
                        Int_Val(x1), Int_Val(x2) -> Bool_Val(x1 >= x2)
                        | _, _ -> raise (TypeError "Expected type int"))
| LessEqual(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with 
                        Int_Val(x1), Int_Val(x2) -> Bool_Val(x1 <= x2)
                        | _, _ -> raise (TypeError "Expected type int"))
| Equal(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with 
                          Bool_Val(x1), Bool_Val(x2) -> Bool_Val(x1 = x2)
                        | Int_Val(x1), Int_Val(x2) -> Bool_Val(x1 = x2)
                        | _, _ -> raise (TypeError "Expected same types"))
| NotEqual(e1, e2) -> let exp1 = eval_expr env e1 in 
                 let exp2 = eval_expr env e2 in 
                 (match exp1, exp2 with 
                          Bool_Val(x1), Bool_Val(x2) -> Bool_Val(x1 <> x2)
                        | Int_Val(x1), Int_Val(x2) -> Bool_Val(x1 <> x2)
                        | _, _ -> raise (TypeError "Expected same types"))


let rec eval_stmt env s =
  match s with
  | NoOp -> env
  | Seq (s1, s2) -> 
      let env' = eval_stmt env s1 in
      eval_stmt env' s2
  | Declare (t, id) -> 
      if List.mem_assoc id env then 
        raise (DeclareError ("Variable " ^ id ^ " already declared"))
      else
        let value = match t with
          | Int_Type -> Int_Val 0
          | Bool_Type -> Bool_Val false
        in
        (id, value) :: env
  | Assign (id, e) ->
      let v = eval_expr env e in
      if not (List.mem_assoc id env) then 
        raise (DeclareError ("Variable " ^ id ^ " not declared"))
      else
        let env' = List.remove_assoc id env in
        (id, v) :: env'
  | If (e, s1, s2) ->
      let v = eval_expr env e in
      (match v with
       | Bool_Val true -> eval_stmt env s1
       | Bool_Val false -> eval_stmt env s2
       | _ -> raise (TypeError "If condition must be a boolean"))
  | While (e, s) ->
      let rec loop env =
        let v = eval_expr env e in
        match v with
        | Bool_Val true ->
            let env' = eval_stmt env s in
            loop env'
        | Bool_Val false -> env
        | _ -> raise (TypeError "While condition must be a boolean")
      in
      loop env
  | For (id, e1, e2, s) ->
      let start = eval_expr env e1 in
      let finish = eval_expr env e2 in
      (match start, finish with
       | Int_Val start_val, Int_Val finish_val -> 
           let rec loop env i =
             if i <= finish_val then
               let env' = eval_stmt ((id, Int_Val i) :: env) s in
               loop env' (i + 1)
             else env
           in
           loop env start_val
       | _ -> raise (TypeError "For loop bounds must be integers"))
  | Print e ->
      let v = eval_expr env e in
      (match v with
       | Int_Val i -> let _ = print_output_int i in let () = print_output_newline () in env
       | Bool_Val b -> let _ = print_output_bool b in let () = print_output_newline () in env)
