(*Write a function interp that accepts as input a program written in
E, interprets it, and returns the integer result. For example:
- interp (NUM 1);
val it = 1 : int
- interp (PLUS (NUM 1, NUM 2));
val it = 3 : int
- interp (PLUS (PLUS (NUM 1, NUM 2), NUM 3));
val it = 6 : int
- interp (PLUS (PLUS (NUM 1, NUM 2), (TIMES (NUM 3, NUM 4))));
val it = 15 : int*)

datatype E = NUM of int | PLUS of E * E | TIMES of E * E (* given to us in assignment*)

fun interp (NUM n) = n
    | interp (PLUS (e1, e2)) = interp e1 + interp e2
    | interp (TIMES (e1, e2)) = interp e1 * interp e2;

(*Map on Lists and Trees
As in most functional languages (including Javascript and Haskell),
map is a built-in higher-order function which takes two arguments,
a function F and a list L, and returns a similar list with F applied to
each element in L. For example :
- fun square x = x * x;
val square = fn : int -> int
- val L = [1,2,3,4,5];
val L = [1,2,3,4,5] : int list
- map square L;
val it = [1,4,9,16,25] : int list
cis 425, hw 3 – sml 2
1. Define map to work as expected on lists.*)

fun map f [] = []
    | map f (x::xs) = (f x) :: (map f xs); (* list is empty and return empty list, otherwise 
    apply f to head x and recurse on tail *)

(*2. Suppose we have this datatype for ML-style nested lists (i.e. trees)
of integers:
datatype tree = NIL | CONS of (tree * tree) | LEAF of int;
Write a treemap function that takes a function and a tree and maps
the function onto each of the terminal elements of that list *)

datatype trees = NIL | CONS of (tree * tree) | LEAF of int;

fun treemap f NIL = NIL
    | treemap f (LEAF n) = LEAF (f n)
    | treemap f (CONS (t1, t2)) = CONS (treemap f t1, treemap f t2);
    (*NIL -> return NIL (basecase), LEAF n -> apply f to integer value, CONS (t1, t2) -> 
    recursiely apply treemap to both trees*)

(*Define the reduce function in ML to work as expected on lists.
Recall that the reduce function takes in a function a list and an
accumulator combines all the elements of the list using the given
function.
- fun add x y = x + y;
val add = fn : int -> int -> int
- val L = [1, 2, 3, 4, 5];
val L = [1,2,3,4,5] : int list
- reduce add L 0;
val it = 15 : int *)

fun reduce f [] acc = acc
    | reduce f (x :: xs) acc = reduce f xs (f x acc);
    (*if list is empty, returnt the accumulator, else 
    apply f to current element x and the acc, then recursively process the rest of xs*)


datatype 'a tree = LEAF of 'a
                 | NODE of 'a tree * 'a tree; (*each leaf stores value type a, each node has two subtrees*)
 (*Define: reduce : ('a * 'a -> 'a) -> 'a tree -> 'a
    so first arg is bin operator
    second is a tree
    result is a single value that combines all leaves using that operator*)

fun treereduce oper (LEAF x) = xs
    | treereduce oper (NODE (t1, t2)) = oper (treereduce oper t1, treereduce oper t2);
    (* if tree is just a LEAF x, return x, if its NODE (t1, t2) recursively reduce each
    subtree and then apply oper to the two results*)
