(*In this final part of the assignment, you must build a static analyzer for a simpler version of the MiniML
language parsed in Assignment 1. This includes scope resolution and a type inference engine.1


Your solution to this part of the assignment must be in a file called semantics.ml.
You are provided with the following AST:
type expr =
| Var of string
| Int of int
| Bool of bool
| Add of expr * expr
| If of expr * expr * expr
| Let of string * expr * expr (* let x = e1 in e2 *)
| Fun of string * expr (* fun x -> e *)
| App of expr * expr (* e1 e2 *)


Problem 3.1: Scope and Binding Resolution (10 pts)
Write a function check_scope : string list -> expr -> unit, where the string list represents the
lexical environment of currently bound variable names.

The function should traverse the AST. If it encounters a Var x where x is not in the environment, it should

raise a custom exception UnboundVariable x.
Important Note: Pay close attention to how the environment grows in Let and Fun nodes, and ensure you
are strictly implementing lexical scoping*)

type expr =
| Var of string
| Int of int
| Bool of bool
| Add of expr * expr
| If of expr * expr * expr
| Let of string * expr * expr (* let x = e1 in e2 *)
| Fun of string * expr (* fun x -> e *)
| App of expr * expr (* e1 e2 *)


exception UnboundVariable
let rec search lst  v = 
  match lst with
  | []  -> raise UnboundVariable 
  | h::t when h = v -> ()
  | _::t-> search t v;; (* if the current element isn't dup, keep*)

let rec check_scope(string_list, expr1) = 
  match expr1 with 
  | App(expr1, expr2) ->              
    check_scope(string_list, expr1);  (*try and check the first expression*)
    check_scope(string_list, expr2);  (*try and check the first expression*)
  | Fun (variable_name, expr) ->      
    check_scope(variable_name::string_list, expr)   (*funct. parameter is part of the inner function's environment*)                 
  | Let (variable_name, expr1, expr2) -> (*MUST have IN keyword*)
    check_scope(string_list, expr1);
    check_scope(variable_name::string_list, expr2);  (*add variable_name to scope for expression*)
  | If (expr1, expr2, expr3)  -> 
    check_scope(string_list, expr1);  
    check_scope(string_list, expr2);  
    check_scope(string_list, expr3);                     (*IF expr THEN expr2 ELSE expr3*)
  | Add (arg1, arg2) -> 
    check_scope(string_list, arg1); 
    check_scope(string_list, arg2);
  | Bool value  -> ()
  | Int value   -> ()
  | Var variable_name -> search string_list variable_name;;

(*Problem 3.2: Type Constraint Generation (20 pts)
To perform type inference, we first assign type variables to every expression and generate equations (constraints). You are provided with the following type definition:
type typ =
| TInt
| TBool
| TVar of string
| TArrow of typ * typ (* T1 -> T2 *)
Write a function gen_equations : typ env -> expr -> typ * (typ * typ) list. Given an environment mapping variable names to their typ, and an expr, return a tuple containing:
1. The type of that expression (which may be a newly generated TVar).
2. A list of constraints (equations) that must be true for the program to be well-typed.
Example rule for Add(e1, e2): Generate equations stating that the type of e1 must equal TInt, the
type of e2 must equal TInt, and the type of the whole Add expression is TInt.
*)

type typ =
| TInt
| TBool
| TVar of string
| TArrow of typ * typ (* T1 -> T2 *)
let rec search_typ lst  v = 
  match lst with
  | []  -> raise UnboundVariable ;
  | (name, type_t)::tail when name = v -> type_t;
  | _::t-> search_typ t v;; (* if the current element isn't dup, keep*)

    (*given a *)
  


    
let make_unique_name_generator () =
  let pt = ref 0 in
    fun () -> 
      pt := !pt + 1;
      TVar("_" ^ string_of_int !pt);;
(*from an Add: (add1 ) + (add2 ) return a tuple of *)
let current_name = make_unique_name_generator();;

type env = ( string * typ) list
(*typ env -> expr -> typ * (typ * typ) list
*)
let rec gen_equations1(env, expression) = 
  match expression with 
  (* f x
  Find the type of f from the context
  find the type of x from the type of f
  Constraints: 
  type(f) = TArrow(typ parameter, type result)
  *)
  | App(expr1, expr2) ->        let t_result = current_name() in  (*type *)    
    let (type_f, f_constraints) = gen_equations1(env, expr1) in
    let (type_x, x_constraints) = gen_equations1(env, expr2) in
    (t_result, [(type_f, TArrow(type_x, t_result))]@f_constraints@x_constraints)
    (*Function types: 
    fun x -> body
    recursively computes the type of the body after binding a variable in context for the parameter 
    returns a TArrow type w/ parameter type -> body type
    *)
  | Fun(variable_name, body) -> 
    let var_type = current_name() in  (*create a new unique type for the param*)
    let (body_type, body_constraints) = gen_equations1((variable_name, var_type)::env, body) in 
    (TArrow(var_type, body_type), body_constraints)
    (*let types
    accept a variable name, find the 
    *)
  | Let (variable_name, expr1, expr2) -> (*MUST have IN keyword*)
    let (bound_type, bound_constraints) = gen_equations1(env, expr1) in 
    let (let_type, let_constraints) = gen_equations1((variable_name, bound_type)::env, expr2) in (let_type, bound_constraints@let_constraints)

  (*if E1 then E2 else E3*)
  (*constraints: T(E1) = BOOL *)
  (*T(E2) = T(E3 ) = new type variable*)
  | If (expr1, expr2, expr3)  -> 
    let type_name = current_name() in 
    let (expr1_type, expr1_constraints) = (gen_equations1(env, expr1)) in 
    let (expr2_type, expr2_constraints) = (gen_equations1(env, expr2)) in 
    let (expr3_type, expr3_constraints) = gen_equations1(env, expr3) in 
    (type_name, [(expr1_type, TBool);  (expr2_type, type_name); (expr3_type, type_name); (expr2_type,expr3_type)]@expr1_constraints@expr2_constraints@expr3_constraints)
    (*Constraint: arg1 is an int 
    arg2 type is an int
    result is an int*)
  | Add (arg1, arg2) -> 
    let (expr1_type, expr1_constraints) = (gen_equations1(env, arg1)) in 
    let (expr2_type, expr2_constraints) = (gen_equations1(env, arg2)) in 
    (TInt, [(expr1_type, TInt); (expr2_type, TInt)]@expr1_constraints@expr2_constraints)
  | Var variable_name -> (search_typ env variable_name, [])
  | Int(num) -> (TInt, [])
  | Bool(value) -> (TBool, []);;

gen_equations1([], Add(Int(1), Int(1)))

(*
typ env -> expr -> typ * (typ * typ) list*)



let rec gen_equations environment expression = 
  match expression with 
  (* f x
  Find the type of f from the context
  find the type of x from the type of f
  Constraints: 
  type(f) = TArrow(typ parameter, type result)
  *)
  | App(expr1, expr2) ->        
    let t_result = current_name() in  (*type *)    
    let (type_f, f_constraints) = gen_equations environment expr1 in
    let (type_x, x_constraints) = gen_equations environment expr2 in
    (t_result, [(type_f, TArrow(type_x, t_result))]@f_constraints@x_constraints)

    (*Function types: 
    fun x -> body
    recursively computes the type of the body after binding a variable in context for the parameter 
    returns a TArrow type w/ parameter type -> body type
    *)
  | Fun(variable_name, body) -> 
    let var_type = current_name() in  (*create a new unique type for the param*)
    let (body_type, body_constraints) = (gen_equations ((variable_name, var_type)::environment) body) in 
    (TArrow(var_type, body_type), body_constraints)

    (*let types
    accept a variable name, find the 
    *)
  | Let (variable_name, expr1, expr2) -> (*MUST have IN keyword*)
    let (bound_type, bound_constraints) = gen_equations environment expr1 in 
    let (let_type, let_constraints) = (gen_equations ((variable_name, bound_type)::environment) expr2) in (let_type, bound_constraints@let_constraints)

  (*if E1 then E2 else E3*)
  (*constraints: T(E1) = BOOL *)
  (*T(E2) = T(E3 ) = new type variable*)
  | If (expr1, expr2, expr3)  -> 
    let type_name = current_name() in 
    let (expr1_type, expr1_constraints) = (gen_equations environment expr1) in 
    let (expr2_type, expr2_constraints) = (gen_equations environment expr2) in 
    let (expr3_type, expr3_constraints) = (gen_equations environment  expr3) in 
    (type_name, [(expr1_type, TBool);  (expr2_type, type_name); (expr3_type, type_name); (expr2_type,expr3_type)]@expr1_constraints@expr2_constraints@expr3_constraints)
    
    (*Constraint: arg1 is an int 
    arg2 type is an int
    result is an int*)
  | Add (arg1, arg2) -> 
    let (expr1_type, expr1_constraints) = (gen_equations environment  arg1) in 
    let (expr2_type, expr2_constraints) = (gen_equations environment arg2) in 
    (TInt, [(expr1_type, TInt); (expr2_type, TInt)]@expr1_constraints@expr2_constraints)
  | Var variable_name -> (search_typ environment variable_name, [])
  | Int(num) -> (TInt, [])
  | Bool(value) -> (TBool, []);;

gen_equations [] (Add(Int(1), Int(1)))


let rec unify constraint_list = 
  match constraint_list with
  | [] -> []
  
  (*If t1 and t2 are both the same simple type—i.e. both the same type variable 'x, or both int or both bool— then return unify(C'). In this case, the constraint contained no useful information, so we're tossing it out and continuing.*)
  | (a, b) :: tail when a = b-> unify(tail)
  | 
