fun merge (xs, x)s = Cons(head xs, merge (ys, xs));


fun make_ints f =
    let
      fun make_pos n = Cons((n, fn), fn () => make_pos (n+1))
      fun make_neg n = Cons((n, f n), fn () => make_neg (n-1))
    in
      merge (make_pos 0, make_neg (~1))
    end;

(*A: We want: merge : 'a Seq * 'a Seq -> 'a Seq *)

fun merge (Nil, ys) = ys
  | merge (xs, Nil) = xs
  | merge (Cons (x, xf), ys) = Cons (x, fn () => merge (ys, xf()));


(* B: write compose so: Compose should take a function f and a function g and return a function h such
that h( x) = f ( g( x))*)

fun compose (f, g) =
  let 
    fun h x = apply (f, apply (g, x))
  in 
    make_ints h
  end;

(*Write down ML expressions of type typ corresponding to the abstract syntax trees for
each of the following type expressions: *)
datatype typ = VAR of string | INT | BOOL | ARROW of typ * typ

(*(a) int*) 
INT

(*(b) int -> bool*)
ARROW (INT, BOOL)

(*(c) (’a -> ’b) -> (’a -> ’b)*)
(* ('a -> 'b) is ARROW (VAR "a", VAR "b"), so: *)
ARROW (ARROW (VAR "a", VAR "b"), ARROW (VAR "a", VAR "b"))


(*Write down ML expressions of type term corresponding to the abstract syntax trees
for each of the following expressions*)
(*(a) succ (pred 5)*)
AST_APP (AST_SUCC, AST_APP (AST_PRED, AST_NUM 5))

(*(b) if 7 then true else 5*)
AST_IF (AST_NUM 7, AST_BOOL true, AST_NUM 5)

(*(c) fn a : int => f a a)*)
AST_FUN ("a", INT,
  AST_APP (AST_APP (AST_ID "f", AST_ID "a"), AST_ID "a"))


exception TypeError of string

type env = (string * typ) list

fun lookup (E:env) x =
  case List.find (fn (y,_) => y = x) E of
    SOME (_,t) => t
  | NONE => raise TypeError ("Unbound identifier: " ^ x)

fun typeOf (E:env) (e:term) : typ =
  case e of
      (* (ID) rule *)
      AST_ID x => lookup E x

    (* (NUM), (TRUE), (FALSE) rules *)
    | AST_NUM _ => INT
    | AST_BOOL _ => BOOL

    (* (SUCC), (PRED), (ISZERO) rules *)
    | AST_SUCC => ARROW (INT, INT)
    | AST_PRED => ARROW (INT, INT)
    | AST_ISZERO => ARROW (INT, BOOL)

    (* (IF) rule *)
    | AST_IF (e1, e2, e3) =>
        let
          val t1 = typeOf E e1
          val t2 = typeOf E e2
          val t3 = typeOf E e3
        in
          case t1 of
              BOOL =>
                if t2 = t3 then t2
                else raise TypeError "Branches of if have different types"
            | _ => raise TypeError "Condition of if must have type bool"
        end

    (* (→ INTRO) rule *)
    | AST_FUN (x, t1, body) =>
        let
          val E' = (x, t1) :: E
          val t2 = typeOf E' body
        in
          ARROW (t1, t2)
        end

    (* (→ ELIM) rule *)
    | AST_APP (e1, e2) =>
        let
          val t1 = typeOf E e1
          val t2 = typeOf E e2
        in
          case t1 of
              ARROW (targ, tres) =>
                if t2 = targ then tres
                else raise TypeError "Argument type mismatch in application"
            | _ => raise TypeError "Left side of application must be a function"
        end
