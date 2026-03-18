(* CSE 341, Spring 2019, Assignment 3 *)
(* Due: Monday April 29, 11:00PM *)

(* 
   You will define several SML functions. Many will be very short because they 
   will use other higher-order functions. You may use functions in ML's library; 
   the problems point you toward the useful functions and often require that you 
   use them. The sample solution is about 120 lines, including the provided code,
   but not including the challenge problem. Note that problems with 1-line answers 
   can still be challenging, perhaps because the answers are intended to be so short.
*)

(* ---------------------------------------------------------------------- *)
(* Problem 1: only_lowercase *)
(* 
   Write a function only_lowercase that takes a string list and returns a string 
   list that has only the strings in the argument that start with an lowercase letter. 
   Assume all strings have at least 1 character. Use List.filter, Char.isLower, and 
   String.sub to make a 1-2 line solution.
   
   Type: string list -> string list
*)
fun only_lowercase (xs : string list) : string list =
List.filter (fn s => Char.isLower (String.sub(s, 0))) xs
   


(* ---------------------------------------------------------------------- *)
(* Problem 2: longest_string1 *)
(* 
   Write a function longest_string1 that takes a string list and returns the 
   longest string in the list. If the list is empty, return "". In the case of 
   a tie, return the string closest to the beginning of the list. Use foldl, 
   String.size, and no recursion (other than the implementation of foldl is recursive).
   
   Type: string list -> string
*)
fun longest_string1 (xs : string list) : string =
      List.foldl (fn (s, acc) => if String.size s > String.size acc then s else acc) "" xs


(* ---------------------------------------------------------------------- *)
(* Problem 3: longest_string2 *)
(* 
   Write a function longest_string2 that is exactly like longest_string1 except 
   in the case of ties it returns the string closest to the end of the list. 
   Your solution should be almost an exact copy of longest_string1. Still use 
   foldl and String.size.
   
   Type: string list -> string
*)
fun longest_string2 (xs : string list) : string =
    List.foldr (fn (s, acc) => if String.size s >= String.size acc then s else acc) "" xs


(* ---------------------------------------------------------------------- *)
(* Problem 4: longest_string_helper, longest_string3, longest_string4 *)
(* 
   Write functions longest_string_helper, longest_string3, and longest_string4 such that:
   
   • longest_string3 has the same behavior as longest_string1 and longest_string4 has 
     the same behavior as longest_string2.
   
   • longest_string_helper has type (int * int -> bool) -> string list -> string
     (notice the currying). This function will look a lot like longest_string1 and 
     longest_string2 but is more general because it takes a function as an argument.
   
   • If longest_string_helper is passed a function that behaves like > (so it returns 
     true exactly when its first argument is strictly greater than its second), then 
     the function returned has the same behavior as longest_string1.
   
   • longest_string3 and longest_string4 are defined with val-bindings and partial 
     applications of longest_string_helper.
*)

fun longest_string_helper (f : int * int -> bool) (xs : string list) : string =
      List.foldl (fn (s, acc) => if f (String.size s, String.size acc) then s else acc) "" xs
    


val longest_string3 : string list -> string =
     longest_string_helper (fn (x, y) => x > y)
    


val longest_string4 : string list -> string =
       longest_string_helper (fn (x, y) => x >= y)


(* ---------------------------------------------------------------------- *)
(* Problem 5: longest_lowercase *)
(* 
   Write a function longest_lowercase that takes a string list and returns the 
   longest string in the list that begins with a lowercase letter, or "" if there 
   are no such strings. Assume all strings have at least 1 character. Use a 
   val-binding and the ML library's o operator for composing functions. Resolve 
   ties like in problem 2.
   
   Type: string list -> string
*)
val longest_lowercase : string list -> string =
only_lowercase
  >> longest_string1


(* ---------------------------------------------------------------------- *)
(* Problem 6: caps_no_X_string *)
(* 
   Write a function caps_no_X_string that takes a string and returns the string 
   that is like the input except every letter is capitalized and every "x" or "X" 
   is removed (e.g., "aBxXXxDdx" becomes "ABDD"). Use a val binding, ML's o 
   operator, 2–3 library functions in the String module, 1 in the Char module, 
   and 1–2 in the List module. Browse the module documentation to find the most 
   useful functions. Note ML has strange syntax for character literals, e.g., #"A".
   
   Type: string -> string
*)
val caps_no_X_string : string -> string =
    String.implode 
    o List.filter (fn c => c <> #"X") 
    o List.map Char.toUpper 
    o String.explode


(* ---------------------------------------------------------------------- *)
(* PROBLEMS 7-8: Helper functions for pattern matching problems *)

(* 
   The next two problems involve writing functions over lists that will be useful 
   in later problems.
*)

(* Problem 7: first_answer *)
(* 
   Write a function first_answer of type ('a -> 'b option) -> 'a list -> 'b 
   (notice the 2 arguments are curried). The first argument should be applied to 
   elements of the second argument in order until the first time it returns SOME v 
   for some v and then v is the result of the call to first_answer. If the first 
   argument returns NONE for all list elements, then first_answer should raise the 
   exception NoAnswer. 
   
   Hints: Sample solution is 5 lines and does nothing fancy.
   
   Type: ('a -> 'b option) -> 'a list -> 'b
*)
exception NoAnswer

fun first_answer f xs =
    case xs of
        [] => raise NoAnswer
      | x::xs' => (case f x of
                      NONE => first_answer f xs'
                    | SOME v => v)


(* ---------------------------------------------------------------------- *)
(* Problem 8: all_answers *)
(* 
   Write a function all_answers of type ('a -> 'b list option) -> 'a list -> 'b list option
   (notice the 2 arguments are curried). The first argument should be applied to elements 
   of the second argument. If it returns NONE for any element, then the result for 
   all_answers is NONE. Else the calls to the first argument will have produced 
   SOME lst1, SOME lst2, ... SOME lstn and the result of all_answers is SOME lst 
   where lst is lst1, lst2, ..., lstn appended together (order doesn't matter).
   
   Hints: The sample solution is 8 lines. It uses a helper function with an accumulator 
   and uses @. Note all_answers f [] should evaluate to SOME [].
   
   Type: ('a -> 'b list option) -> 'a list -> 'b list option
*)
fun all_answers (f : 'a -> 'b list option) (xs : 'a list) : 'b list option =
    List.foldl (fn (x, acc) =>
        case (acc, f x) of
            (SOME lst_acc, SOME lst) => SOME (lst @ lst_acc)
          | _ => NONE
    ) (SOME []) xs
    


(* ---------------------------------------------------------------------- *)
(* PATTERN MATCHING DATATYPES *)

(* 
   The remaining problems use these type definitions, which are inspired by the 
   type definitions an ML implementation would use to implement pattern matching.
*)

datatype pattern = WildcardP 
                 | VariableP of string 
                 | UnitP 
                 | ConstantP of int
                 | ConstructorP of string * pattern 
                 | TupleP of pattern list

datatype valu = Constant of int 
              | Unit 
              | Constructor of string * valu 
              | Tuple of valu list

(* 
   Given valu v and pattern p, either p matches v or not. If it does, the match 
   produces a list of string * valu pairs; order in the list does not matter. 
   The rules for matching should be unsurprising:
   
   • WildcardP matches everything and produces the empty list of bindings.
   • VariableP s matches any value v and produces the one-element list holding (s,v).
   • UnitP matches only Unit and produces the empty list of bindings.
   • ConstantP 17 matches only Constant 17 and produces the empty list of bindings 
     (and similarly for other integers).
   • ConstructorP(s1,p) matches Constructor(s2,v) if s1 and s2 are the same string 
     (you can compare them with =) and p matches v. The list of bindings produced 
     is the list from the nested pattern match.
     We call the strings s1 and s2 the constructor name.
   • TupleP ps matches a value of the form Tuple vs if ps and vs have the same 
     length and for all i, the ith element of ps matches the ith element of vs. 
     The list of bindings produced is all the lists from the nested pattern matches 
     appended together.
   • Nothing else matches.
*)

(* ---------------------------------------------------------------------- *)
(* Problem 9: Provided helper function g *)

(* 
   A function g has been provided to you. Use it for the problems below.
*)

fun g (f : unit -> int) (u : unit -> int) (p : pattern) : int =
    case p of
        WildcardP => f ()
      | VariableP s => u ()
      | ConstructorP (_, p') => g f u p'
      | TupleP ps => List.foldl (fn (p', i) => (g f u p') + i) 0 ps
      | _ => 0

(* ---------------------------------------------------------------------- *)
(* Problem 9(a): Describe function g *)

(* 
   (a) In an ML comment, describe in a few English sentences the arguments that g 
   takes and what g computes (not how g computes it, though you will have to understand 
   that to determine what g computes). Note you write no code for this subproblem.
   
   ANSWER: (write your answer here as an ML comment)
*)

(* 
   Function g takes two functions and a pattern as arguments. The first function 
   is called when the pattern is a WildcardP, and the second function is called 
   when the pattern is a VariableP. For ConstructorP patterns, g recursively calls 
   itself on the nested pattern. For TupleP patterns, g applies itself to each 
   pattern in the list and sums the results. For other patterns (UnitP and ConstantP), 
   g returns 0. Essentially, g computes a value based on the structure of the pattern, 
   using the provided functions for specific pattern types.
*) 



(* ---------------------------------------------------------------------- *)
(* Problem 9(b): count_wildcards *)
(* 
   (b) Use g to define a function count_wildcards that takes a pattern and returns 
   how many WildcardP patterns it contains.
   
   Type: pattern -> int
*)
val count_wildcards : pattern -> int =
    g (fn () => 1) (fn () => 0)


(* ---------------------------------------------------------------------- *)
(* Problem 9(c): count_wild_and_variable_lengths *)
(* 
   (c) Use g to define a function count_wild_and_variable_lengths that takes a 
   pattern and returns the number of Wildcard patterns it contains plus the sum of 
   the string lengths of all the variables in the variable patterns it contains. 
   (Use String.size. We care only about variable names; the constructor names are 
   not relevant.)
   
   Type: pattern -> int
*)
val count_wild_and_variable_lengths : pattern -> int =
      g (fn () => 1) (fn () => 0)


(* ---------------------------------------------------------------------- *)
(* Problem 9(d): count_a_var *)
(* 
   (d) Use g to define a function count_a_var that takes a string and a pattern 
   (as a pair) and returns the number of times the string appears as a variable 
   in the pattern. We care only about variable names; the constructor names are 
   not relevant.
   
   Type: string * pattern -> int
*)
val count_a_var : string * pattern -> int =
      fn (s, p) => g (fn () => 0) (fn () => 0)
    


(* ---------------------------------------------------------------------- *)
(* Problem 10: check_pat *)
(* 
   Write a function check_pat that takes a pattern and returns true if and only 
   if all the variables appearing in the pattern are distinct from each other 
   (i.e., use different strings). The constructor names are not relevant. 
   
   Hints: The sample solution uses two helper functions. The first takes a pattern 
   and returns a list of all the strings it uses for variables. Using foldl with 
   a function that uses @ is useful in one case. The second takes a list of strings 
   and decides if it has repeats. List.exists may be useful. Sample solution is 
   15 lines. These are hints: We are not requiring foldl and List.exists here, 
   but they make it easier.
   
   Type: pattern -> bool
*)
fun check_pat (p : pattern) : bool =
List.exists (fn s => List.exists (fn t => s = t) ts) ss
    where
        val ss = get_vars p
        val ts = get_vars p
and get_vars (p : pattern) : string list =
    case p of
        WildcardP => []
      | VariableP s => [s]
      | ConstructorP (_, p') => get_vars p'
      | TupleP ps => List.foldl (fn (p', acc) => get_vars p' @ acc) [] ps
      | _ => []
    


(* ---------------------------------------------------------------------- *)
(* Problem 11: match *)
(* 
   Write a function match that takes a valu * pattern and returns a 
   (string * valu) list option, namely NONE if the pattern does not match and 
   SOME lst where lst is the list of bindings if it does. Note that if the value 
   matches but the pattern has no patterns of the form VariableP s, then the 
   result is SOME []. 
   
   Hints: Sample solution has one case expression with 7 branches. The branch for 
   tuples uses all_answers and ListPair.zip. Sample solution is 13 lines. Remember 
   to look above for the rules for what patterns match what values, and what 
   bindings they produce. These are hints: We are not requiring all_answers and 
   ListPair.zip here, but they make it easier.
   
   Type: valu * pattern -> (string * valu) list option
*)
fun match (v : valu, p : pattern) : (string * valu) list option =
case (v,p) of let
    (Constant n, ConstantP m) => if n = m then SOME [] else NONE
  | (Unit, UnitP) => SOME []
  | (Constructor (s1, v'), ConstructorP (s2, p')) => 
        if s1 = s2 then match (v', p') else NONE
  | (Tuple vs, TupleP ps) => 
        if List.length vs = List.length ps then 
            all_answers (fn (vp) => match vp) (ListPair.zip (vs, ps))
        else NONE
  | (v', VariableP s) => SOME [(s, v')]
  | (_, WildcardP) => SOME []
  | _ => NONE
end
    


(* ---------------------------------------------------------------------- *)
(* Problem 12: first_match *)
(* 
   Write a function first_match that takes a value and a list of patterns and 
   returns a (string * valu) list option, namely NONE if no pattern in the list 
   matches or SOME lst where lst is the list of bindings for the first pattern 
   in the list that matches. Use first_answer and a handle-expression. 
   
   Hints: Sample solution is 3 lines.
   
   Type: valu -> pattern list -> (string * valu) list option
*)
fun first_match (v : valu) (ps : pattern list) : (string * valu) list option =
      first_answer (fn p => match (v, p)) ps
    


(* ---------------------------------------------------------------------- *)
(* CHALLENGE PROBLEM: typecheck_patterns *)

(* 
   (Challenge Problem) Write a function typecheck_patterns that "type-checks" a 
   pattern list. Types for our made-up pattern language are defined by:
*)

datatype typ = AnythingT 
             | UnitT 
             | IntT 
             | TupleT of typ list 
             | DatatypeT of string

(* 
   typecheck_patterns should have type ((string * string * typ) list) * (pattern list) -> typ option.
   
   The first argument contains elements that look like ("foo","bar",IntT), which 
   means constructor foo makes a value of type Datatype "bar" given a value of 
   type IntT. Assume list elements all have different first fields (the constructor 
   name), but there are probably elements with the same second field (the datatype 
   name). Under the assumptions this list provides, you "type-check" the pattern 
   list to see if there exists some typ (call it t) that all the patterns in the 
   list can have. If so, return SOME t, else return NONE.
   
   You must return the "most lenient" type that all the patterns can have. For 
   example, given patterns TupleP [VariableP "x", VariableP "y"] and 
   TupleP [WildcardP, WildcardP], return SOME (TupleT [AnythingT, AnythingT]) 
   even though they could both have type TupleT [IntT, IntT]. As another example, 
   if the only patterns are TupleP [WildcardP, WildcardP] and 
   TupleP [WildcardP, TupleP [WildcardP, WildcardP]], you must return 
   SOME (TupleT [AnythingT, TupleT[AnythingT, AnythingT]]).
   
   Type: ((string * string * typ) list) * (pattern list) -> typ option
*)
fun typecheck_patterns (cs : (string * string * typ) list, ps : pattern list) : typ option =
    


(* ---------------------------------------------------------------------- *)
(* END OF ASSIGNMENT 3 *)
