let rec find_duplicate (lst, v) = 
    match lst with
    | []  -> []
    | h :: t when h==v -> find_duplicate(t, v) 
    | h :: t -> h::find_duplicate(t, v);; (* if the current element isn't dup, keep*)

let rec  remove_duplicates( lst) = 
    match lst with
    | [] -> lst
    | h::t -> h::remove_duplicates(find_duplicate(t, h));;

    (* return [current element .... next elements (with duplicates of current element removed) with duplicates of next element removed]*)

let lst = [1; 2; 3 ; 1; 5; 6; 6;]
let lst2 = remove_duplicates(lst)


(*(3 points) In programming languages, environments are often represented as lists of key-value pairs (these maps are also known as association lists).
Write a function lookup : 'k -> ('k * 'v) list -> 'v option that takes a key and an environment (a list of tuples) and returns Some value if the key is found, and None otherwise. *)


let rec lookup key env  = 
   match env with 
   | [] -> None
   | (k, v)::tl -> 
        if k = key then Some v
        else lookup key tl

let lst = [("key1": 1234.5); ("key2": 324453.2); ("key3": 22.9)] in
        lookup "key2" lst;
        
(*Then, write a function extend : 'k -> 'v -> ('k * 'v) list -> ('k * 'v) list that adds a
new binding to the front of the environment. This is a demonstration of how shadowing works.*)

(*if the key isn't found then return the new (k,v  ) prepended to original list *)
let rec  extend k v env = 
      if lookup k env != None then env
      else (k, v) :: env;;

let n = extend "new" 1.1 lst
lookup "new" lst

(* (c) (3 points) Given the following algebraic data type representing a tiny calculator:
type arith_expr =
| Const of int
| Add of arith_expr * arith_expr
| Mul of arith_expr * arith_expr
Write a function eval : arith_expr -> int that evaluates the input expression expr and returns
the integer result*)

type arith_expr =
| Const of int
| Add of arith_expr * arith_expr
| Mul of arith_expr * arith_expr

(*https://ocaml.org/docs/basic-data-types#user-defined-polymorphic-types*)
let rec eval = function 
   | Const a -> a
   | Add (a, b) -> eval a + eval b
   | Mul (a, b) -> eval a * eval b;;

let b = Add(Const(6), Const(2))
let res = eval b (*should return 8*)
let input2 = Mul(Const(6), Const(2))
let res2 = eval input2 (*should return 12*)


