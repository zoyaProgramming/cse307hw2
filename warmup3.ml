(*
(3 points) Write a function make_counter : unit -> unit -> int such that each call to the returned
function returns the next integer in sequence, starting from 1. That is:
let c = make_counter ();;
c () (* returns 1 *)
c () (* returns 2 *)
c () (* returns 3 *)
let d = make_counter ();;

d () (* returns 1, independent of c *)
2
*)


let make_counter () =
  let pt = ref 0 in
    fun () -> 
      pt := !pt + 1;
      !pt;;


let c1 = make_counter ();;
(* must add double semicolons for successful execution*)
c1 ();; 
c1 ();;

let d = make_counter ();;


(*(3 points) Write a function curry : ('a * 'b -> 'c) -> 'a -> 'b -> 'c that converts an uncur-
ried function into a curried one, and a function uncurry : ('a -> 'b -> 'c) -> ('a * 'b -> 'c)
that does the reverse. Verify that curry (uncurry f) x y is equivalent to f x y for a simple example*)


let  curry f x y  = f (x, y)
let uncurry f (x, y) = f x y
let add (x , y)= ( x + y)
let curried_add = curry add
let uncurried_add = uncurry curried_add


(*3 points) Consider the following scenario: a function apply_twice takes a function f and a value
x and applies f to x twice. Write this function. What is the most general type OCaml infers for
apply_twice? Write this type as a comment and explain in one or two sentences why the type has
the shape it does*)

let apply_twice f x = 
  let x_inner = f x in 
    f x_inner;;

let apply_twice2 f x = f (f x)

let apply_twice3 f (x) = f(f(x))


let apply_twice3 (f, x) = f(f(x))
(* 
type ('a -> 'a) -> 'a -> 'a
It takes a function that takes a certain type a and returns the same type
(because the return of f in inner call must be used as a parameter of f in
 the outer call)
Since ocaml , thetakes curried functions by default, so this function
takes one parameter(f) and returns (a function that takes a parameter a and calls f(f(a)) which is of type a) ) 
*)
    
