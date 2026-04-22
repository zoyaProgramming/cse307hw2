(*1.1(a)*)
let x = 1 in
let f = fun () -> x in
let x = 2 in
f ();

This evaluates to 1 because the closure f has x=1 in its referencing environment
when it's defined and because ocaml uses lexical scoping, calling f() uses the
value of x = 1 since it was in its referencing environment.

1.1(b)
let x = 10 in
  let g =
    let x = 20 in
      fun () -> x
  in
    let x = 30 in
      g ()


This evaluates to 20 because as previously mentioned, closures operate on the 
values in their referencing environment at CREATION (in lexical scoping)
and x = 20 is the innermost value of x in scope when fun () -> x is defined
(x = 10 is hidden by shadowing). g() will therefore return 20.

1.1(c)
let make_discount rate = fun price -> price *. (1.0 -. rate)
let discount = make_discount 0.1
let rate = 0.05
let final_price = discount 100.0

This will return 90 if the program uses lexical scoping because the closure discount
would always use the value rate=0.1 since it was created during its referencing environment. 
If the program used dynamic scoping, the program would return 95. The value of 
discount would be fun price -> price *. (1.0 -. rate)
and since in dynamic scoping the function calls use the referencing environment
of the caller instead of the callee, the new rate = 0.05 would be used for the
calculation (100.0 * (1.0 - 0.05)) = 95


(d) (3 points) Identify every binding occurrence and every bound occurrence of x in the code given below.
Briefly describe which binding each use of x refers to. What is the value of g 3?
let x = 5.  < ---- 1st binding occurence
let f x = x * 2
let g y = f y + x

The first binding  of x is (let x = 5)
At f x = x * 2, x would be bound (to whatever parameter is passed in) at call time ,
     ^
and whenever it is called , x * 2 will refer to a reference to that binding.
let g y = f y + x
            ^ creates a new binding x = y whenever g y is called
let g y = f y + x
                ^ this references (x = 5)
g 3 will return 11, because 3 * 2 + 5 = 11

