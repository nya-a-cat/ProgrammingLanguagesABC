;; CSE 341, Spring 2019, Assignment 5
;; Due: Wednesday May 22, 11:00PM

#lang racket

(provide (all-defined-out))

;; ============================================================
;; Struct definitions for mupl language
;; ============================================================

(struct var (s) #:transparent)           ;; var: variable use
(struct int (n) #:transparent)           ;; int: constant integer
(struct add (e1 e2) #:transparent)       ;; add: addition
(struct fun (nameopt formal body) #:transparent) ;; fun: function
(struct isgreater (e1 e2) #:transparent) ;; isgreater: comparison
(struct ifnz (e1 e2 e3) #:transparent)   ;; ifnz: if not zero
(struct call (e1 e2) #:transparent)      ;; call: function call
(struct mlet (s e1 e2) #:transparent)    ;; mlet: let expression
(struct apair (e1 e2) #:transparent)     ;; apair: pair creator
(struct first (e) #:transparent)         ;; first: get first of pair
(struct second (e) #:transparent)        ;; second: get second of pair
(struct munit () #:transparent)          ;; munit: unit value
(struct ismunit (e) #:transparent)       ;; ismunit: test for munit

(struct closure (env f) #:transparent)   ;; closure: function + environment
(struct mpair (e1 e2) #:transparent)     ;; mpair: pair value

;; For challenge problem
(struct fun-challenge (nameopt formal body freevars) #:transparent)

;; ============================================================
;; Problem 1a: Convert Racket list to mupl list
;; ============================================================
;; Takes a Racket list (of mupl values) and produces an analogous mupl list
;; with the same elements in the same order.
;; A mupl list is built using apair for elements and munit for the empty list.
;; Example: (racketlist->mupllist (list (int 1) (int 2) (int 3)))
;;   => (apair (int 1) (apair (int 2) (apair (int 3) (munit))))

(define (racketlist->mupllist lst)
  ;; CHANGE: Recursively convert Racket list to mupl list
  ;; Base case: empty Racket list -> (munit)
  ;; Recursive case: (car lst) paired with (racketlist->mupllist (cdr lst))
  (error "CHANGE: racketlist->mupllist not yet implemented"))

;; ============================================================
;; Problem 1b: Convert mupl list to Racket list
;; ============================================================
;; Takes a mupl list (mpair chains ending in munit) and produces an analogous
;; Racket list (of mupl values) with the same elements in the same order.
;; Example: (mupllist->racketlist (apair (int 1) (apair (int 2) (munit))))
;;   => (list (int 1) (int 2))

(define (mupllist->racketlist lst)
  ;; CHANGE: Recursively convert mupl list to Racket list
  ;; Base case: (munit) -> empty list null
  ;; Recursive case: check if lst is mpair, extract e1 and recursively process e2
  (error "CHANGE: mupllist->racketlist not yet implemented"))

;; ============================================================
;; Problem 2: Implement the mupl interpreter
;; ============================================================

;; Helper function to look up variables in the environment
(define (envlookup env s)
  (cond
    ((null? env) (error (string-append "unbound variable: " s)))
    ((equal? s (caar env)) (cdar env))
    (#t (envlookup (cdr env) s))))

;; Main interpreter function
(define (eval-exp e)
  ;; Racket function that takes a mupl expression e and evaluates it
  ;; under the empty environment, returning the mupl value or calling error
  ;; for run-time type errors or unbound variables.
  (eval-exp-helper e null))

(define (eval-exp-helper e env)
  ;; Helper function for evaluating mupl expressions with a given environment.
  ;; env is a Racket list of Racket pairs (s . value) mapping variable names to values.
  ;; 
  ;; Semantics:
  ;; - (int n): evaluates to itself (int n)
  ;; - (var s): looks up s in env; error if not found
  ;; - (add e1 e2): evaluate both subexpressions; both must be ints; return sum
  ;; - (isgreater e1 e2): evaluate both; both must be ints; 
  ;;   return (int 1) if e1 > e2, else (int 0)
  ;; - (ifnz e1 e2 e3): evaluate e1; if int and not zero, evaluate e2; else e3
  ;; - (fun s1 s2 e): return (closure env (fun s1 s2 e)) - captures current env
  ;; - (call e1 e2): evaluate both; e1 must evaluate to closure; error otherwise
  ;;   evaluate closure's body with env extended by:
  ;;   - s1 (function name) bound to closure (unless s1 is null)
  ;;   - s2 (argument name) bound to result of e2
  ;; - (mlet s e1 e2): evaluate e1, extend env with s->result, evaluate e2
  ;; - (apair e1 e2): evaluate both; return (mpair v1 v2)
  ;; - (first e): evaluate e; if mpair, return e1 field; else error
  ;; - (second e): evaluate e; if mpair, return e2 field; else error
  ;; - (munit): evaluates to itself (munit)
  ;; - (ismunit e): evaluate e; return (int 1) if munit, else (int 0)
  ;; - (closure env f): evaluates to itself
  ;; 
  ;; All values (including closures and munit) evaluate to themselves.
  ;; Type errors and unbound variables should call (error message).
  (error "CHANGE: eval-exp-helper not yet implemented")

;; ============================================================
;; Problem 3a: ifmunit macro
;; ============================================================
;; Returns a mupl expression that evaluates e1, and if the result is mupl's
;; (munit), then evaluates e2 and that is the result; otherwise evaluates e3
;; and that is the result.
;; This is a Racket function that produces a mupl expression (a macro).
;; Do not use eval-exp or closure in this implementation.
;; Sample solution: 1 line.

(define (ifmunit e1 e2 e3)
  ;; CHANGE: Build a mupl expression using ismunit and ifnz
  ;; Use ismunit to test if e1 is munit (returns 0 or 1)
  ;; Use ifnz to check: if ismunit result is not zero (i.e., is munit)
  (error "CHANGE: ifmunit not yet implemented"))

;; ============================================================
;; Problem 3b: mlet* macro
;; ============================================================
;; Takes a Racket list of Racket pairs '((s1 . e1) ... (sn . en)) and a
;; final mupl expression body (en+1).
;; Returns a mupl expression whose value is body evaluated in an environment
;; where each si is bound to the result of evaluating the corresponding ei.
;; Bindings are done sequentially: each ei is evaluated in an environment
;; where s1 through si-1 have already been bound.
;; Example: (mlet* '(("x" . (int 5)) ("y" . (var "x"))) (var "y"))
;;   => evaluates to (int 5)
;; This is implemented by nesting mlet expressions.

(define (mlet* bindings body)
  ;; CHANGE: Recursively build nested mlet expressions
  ;; Base case: empty bindings -> just body
  ;; Recursive case: extract first binding (s . e), create (mlet s e ...)
  ;;   where ... is (mlet* rest-bindings body)
  (error "CHANGE: mlet* not yet implemented"))

;; ============================================================
;; Problem 3c: ifeq macro
;; ============================================================
;; Takes four mupl expressions e1, e2, e3, and e4.
;; Returns a mupl expression that evaluates e1 and e2. If both are integers
;; and equal, the result is e3 evaluated; otherwise the result is e4 evaluated.
;; An error occurs if e1 or e2 evaluates to a non-integer.
;; Important: Assume none of e1, e2, e3, e4 use mupl variables "_x" or "_y".
;; This assumption allows you to ensure e1 and e2 are evaluated exactly once.
;; Build the expression so that e1 and e2 are not re-evaluated.
;; Hint: Use mlet bindings to store e1 and e2 results, then use isgreater
;;   to compare them (or subtract and use ifnz).

(define (ifeq e1 e2 e3 e4)
  ;; CHANGE: Build expression that evaluates e1, e2 exactly once
  ;; Use mlet with "_x" and "_y" to bind results
  ;; Use isgreater to check if equal: (and (not (isgreater _x _y)) (not (isgreater _y _x)))
  ;;   which is equivalent to (add (isgreater _x _y) (isgreater _y _x)) being 0
  ;; Or use ifnz with subtraction logic
  (error "CHANGE: ifeq not yet implemented"))

;; ============================================================
;; Problem 4a: mupl-filter function
;; ============================================================
;; Bind to this variable a mupl function that acts like the ML filter function.
;; The function is curried: it takes a mupl function (predicate) and returns
;; a mupl function that takes a mupl list and applies the predicate to every
;; element. It returns a new mupl list with elements for which the predicate
;; returns a number other than zero (non-zero). An error occurs if the
;; predicate returns a non-number.
;; A mupl list is either munit or (apair element rest-list).
;; The mupl function returned by mupl-filter should be defined as a mupl
;; expression using fun to construct it.
;; Example usage (after eval-exp):
;;   (eval-exp (call (call mupl-filter pred-fn) some-list))

(define mupl-filter
  ;; CHANGE: Create curried mupl function
  ;; (fun "filter-f" "pred" (fun null "lst" ...))
  ;; Inner function processes list: if munit return munit,
  ;;   else call pred on first element, if non-zero include it
  (error "CHANGE: mupl-filter not yet implemented"))

;; ============================================================
;; Problem 4b: mupl-all-gt function
;; ============================================================
;; Bind to this variable a mupl function that takes a mupl integer i and
;; returns a mupl function that takes a mupl list of mupl integers and
;; returns a new mupl list of mupl integers containing the elements of the
;; input list (in order) that are greater than i.
;; Implementation: Use mupl-filter by creating a predicate function that
;; tests if an element is greater than i.
;; This function demonstrates using the mupl-filter macro.
;; The structure should be:
;;   (fun "all-gt-f" "i" (fun null "lst" ...))
;; where the inner function uses mlet to bind mupl-filter's result
;; and creates the appropriate predicate.

(define mupl-all-gt
  ;; CHANGE: Create curried mupl function using mupl-filter
  ;; Outer function takes i, returns function taking list
  ;; Use mlet to bind mupl-filter with a predicate that checks (> element i)
  ;; The predicate should use isgreater
  (error "CHANGE: mupl-all-gt not yet implemented"))

;; ============================================================
;; Problem 5: Challenge - optimized evaluator with free variables
;; ============================================================
;; Write an optimized version of eval-exp that builds closures with
;; smaller environments. When building a closure, use an environment like
;; the current environment but containing only variables that are FREE
;; variables in the function. A free variable is one that appears in the
;; function body without being under some shadowing binding (parameter or let).
;; 
;; To avoid computing free variables multiple times, write a function
;; compute-free-vars that takes an expression and returns a modified
;; expression using fun-challenge (instead of fun) everywhere. The struct
;; fun-challenge has a freevars field storing the set of free variables
;; as a Racket set of Racket strings (use Racket's set operations).
;; 
;; The grader will test compute-free-vars directly, so it must work
;; as a top-level function.

(define (compute-free-vars e)
  ;; CHANGE: Transform expression to replace fun with fun-challenge
  ;; For each fun expression, compute its free variables:
  ;;   - Free vars = vars used in body not bound by nameopt, formal, or nested lets/funs
  ;;   - Use set operations: set, set-add, set-member?, set-remove, set-union
  ;; Process nested expressions recursively
  ;; Input: any mupl expression
  ;; Output: equivalent expression with fun-challenge structs
  (error "CHANGE: compute-free-vars not yet implemented"))

(define (eval-exp-c e)
  ;; Evaluate a mupl expression that has been processed by compute-free-vars.
  ;; Uses fun-challenge structs with pre-computed free variable sets.
  ;; This is the main entry point for the optimized evaluator.
  (eval-exp-c-helper e null))

(define (eval-exp-c-helper e env)
  ;; Helper function for optimized evaluation.
  ;; Similar to eval-exp-helper but:
  ;;   1. Handles fun-challenge structs instead of fun
  ;;   2. When creating closures, builds a minimal environment containing
  ;;      only the free variables specified in freevars field
  ;;   3. To build minimal env: filter current env to keep only vars in freevars
  ;; All other semantics remain the same as eval-exp-helper.
  ;; Use Racket's set membership test set-member? to check if a variable
  ;; is in the freevars set.
  (error "CHANGE: eval-exp-c-helper not yet implemented"))
