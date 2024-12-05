(** CW2, QUESTION 2 **)

(* a (2 marks) *)

type bexp = 
| True (* Represents the boolean value true *)
| False (* Represents the boolean value false *)
| Var of string (* Represents a variable with a name *)
| Neg of bexp (* Represents the negation of a boolean expression *)
| And of bexp * bexp (* Represents the conjunction (AND) of two boolean expressions *)
| Or of bexp * bexp;;  (* Represents the disjunction (OR) of two boolean expressions *)

(* b (3 marks) *)

type env = (string * bool) list;;

exception UndefinedVariable;;



(* eval : bexp -> env -> bool *)

let rec eval (exp : bexp)  (env : env) : bool = 
  match exp with
  | True -> true (* True evaluates to true *)
  | False -> false (* False evaluates to false *)
  (* Lookup the value of the variable 'x' in the environment 'env' *)
  | Var x -> let rec lookup x env =  
    match env with
    | [] -> raise UndefinedVariable (*If the variable isnt found raise an exception*)
    | (y,v) :: xs -> if x  = y then v else lookup x xs (*If the value is found return it, otherwise continue searching the list*)
  in
  lookup x env
  | Neg e -> not (eval e env) (*Negate the evaluation of the sub expression e*)
  | And (e1, e2) -> (eval e1 env) && (eval e2 env) (*Evaluate the conjunction of e1 and e2 *)
  | Or (e1, e2) -> (eval e1 env) || (eval e2 env);; (*Evaluate the disjunction of e1 and e2 *)

(*Test Condition *)
  eval (And (Var "x", Or (Var "y", Neg (Var "x")))) [("x", true); ("y", false)];;


(* c (4 marks) *)

(* varsOf : bexp -> string list *)

(* Function to check if a list contains an element *)
  let rec contains x ys = 
    match ys with
    | [] -> false (*Return false if the list is empty*)
    | y :: zs -> if x = y then true else contains x zs;; (*If the element x is found return true else continue searching*)
  

let rec rem_duplicates xs = 
  match xs with 
  | [] -> [] (*If the input list is empty return empty*)
  | x :: ys -> if  contains x ys then rem_duplicates ys
  else x :: rem_duplicates ys;; (*Remove duplicates by checking each element*)

  let rec varsOf exp  = 
  match exp with
  | True | False -> [] (*Return an empty list for true or false literals*)
  | Var x -> [x] (* Return a list containing the element x  *)
  | Neg e -> varsOf e (* Recursively get the variables in the negated expression *)
  | And (e1, e2) ->
    let v1 = varsOf e1 in
    let v2 = varsOf e2 in
    rem_duplicates (v1 @ v2) (* Combine and remove duplicates from the variables in both sub-expressions *)
  | Or (e1, e2) ->
    let v1 = varsOf e1 in
    let v2 = varsOf e2 in
    rem_duplicates (v1 @ v2);; (* Combine and remove duplicates from the variables in both sub-expressions *)


    (*Test Condition*)
    varsOf (And (Var "x", Or (Var "y", Neg (Var "x"))));;
    varsOf (And (Var "x",Neg( Or (Var "y",  Var "x"))));;
(* d (4 marks) *)



(* allEnvs : string list -> env list *)
let rec allEnvs(vars: string list) : env list = 
  match vars with 
  | [] -> [[]] (* Return a list containing an empty environment if there are no variables *)
  | v :: xs -> 
    let rest = allEnvs xs in 
    (* Helper function to prepend a variable with a given value to each environment*)
    let rec prepend value envs = 
      match envs with
      | [] -> []
      | envs :: ys -> ((v,value) :: envs ) :: prepend value ys
    in
    let true_envs = prepend true rest in (*Prepend true to each environment*)
    let false_envs = prepend false rest in (*Prepend false to each environment*)
    true_envs @ false_envs;; (*Combine the environments with true and false*)

    (*Test Cases*)
    allEnvs ["x"; "y"];;

(* e (2 marks) *)

(* isAlwaysTrue : bexp -> bool *)
let isAlwaysTrue exp = 
  let vars = varsOf exp in
  let envs = allEnvs vars in
  let rec check envs = 
    match envs with
    | [] -> true (*If all environments have been checked return true*)
    | env :: xs -> if eval exp env then check xs else  false (*Evaluate the expression in each environment*)
  in check envs;;

  (*Test Cases*)

  isAlwaysTrue (Or (Var "x", Neg (Var "x")));;

  isAlwaysTrue (Or (Var "x", Var "y"));;

(* f (5 marks) *)

(* simplify : bexp -> env -> bexp *)
(* 
exception UndefinedVariable;; *)

(* Lookup function to find a variable in the environment *)
let rec lookup x env = 
  match env with
  | [] -> raise UndefinedVariable (*If the variable isnt found raise an exception*)
  | (y, v) :: xs -> if x = y then v else lookup x xs;; (*If the value is found return it, otherwise continue searching the list*)


(* Simplify function with type bexp -> env -> bexp *)
let rec simplify (exp : bexp) (env : env) : bexp = 
  match exp with 
  | True -> True (* True remains True *)
  | False -> False (* False remains False *)
  | Var x -> (
      try 
        if lookup x env then True else False (* Replace the variable with its value from the environment *)
      with UndefinedVariable -> Var x (* If the variable is not in the environment, keep it as is *)
    )
  | Neg e -> 
      (match simplify e env with
      | True -> False (* Negate True to False *)
      | False -> True (* Negate False to True *)
      | e' -> Neg e') (* Negate the simplified sub-expression *)
  | And (e1, e2) ->
      (match (simplify e1 env, simplify e2 env) with
      | (False, _) | (_, False) -> False (* AND with False results in False *)
      | (True, e') -> e' (* AND with True results in the other sub-expression *)
      | (e', True) -> e' (* AND with True results in the other sub-expression *)
      | (e1', e2') -> And (e1', e2')) (*Simplify the sub expressions and combine them using AND*)
  | Or (e1, e2) ->
      (match (simplify e1 env, simplify e2 env) with
      | (True, _) | (_, True) -> True (* OR with True results in True *)
      | (False, e') -> e' (* OR with False results in the other sub-expression *)
      | (e', False) -> e' (* OR with False results in the other sub-expression *)
      | (e1', e2') -> Or (e1', e2'));; (*Simplify the sub expressions and combine them using OR *)




    (*Test Case *)
    simplify (And (Var "x", Or (Var "y", Neg (Var "x")))) [("x", true); ("y", false); ("z", true)];;
    simplify (And (Var "x", Or (Var "y", Neg (Var "x")))) [("x", true); ("y", false)];;




