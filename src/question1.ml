(** CW2, QUESTION 1 **)

type pos = int * int;;
type move = NE | NW | SE | SW;;

(* a (4 marks) *)

(* The next function calculates the next position based on the current position (x,y) and the move direction *)


let next (x, y) = function
  | NE -> (x + 1, y + 1) (* If the move is NE (North-East), increment both x and y by 1 *)
  | NW -> (x - 1, y + 1)  (* If the move is NW (North-West), decrement x by 1 and increment y by 1 *)
  | SE -> (x + 1, y - 1)  (* If the move is SE (South-East), increment  x by 1 and decrement y by 1 *)
  | SW -> (x - 1, y - 1)  (* If the move is SW (South-West), decrement both x and y by 1 *)

(* Check if a position exists in a list *)
  let rec exists (x, y) = function
| [] -> false (* the list being empty indicates the position doesnt exist in the list*)
| (a, b) :: xs -> (x = a && y = b) || exists (x, y) xs


(* Check if a position is occupied by an opponent *)
let is_opp (x, y) ys =
  (* Call the 'exists' function to check if the position (x, y) is in the list 'ys' *)
  exists (x, y) ys

(* Filter function to remove elements based on a predicate *)
let rec filter f = function
  | [] -> []  (* If the list is empty, return an empty list *)
  | x :: xs ->  (* Split the list into head 'x' and tail 'xs' *)
      if x = f  (* Check if 'x' satisfies the predicate 'f' *)
      then filter f xs  (* Skip 'x' and filter the rest of 'xs' *)
      else x :: filter f xs  (* Include 'x' and filter the rest of 'xs' *)

(*Check if a position is within bounds*)
let in_bounds (x,y) = 
  x >= 1 && x <=8 && y >=1 && y <= 8


(* isValidSeq : pos -> pos list -> move list -> bool *)


(* Function to validate a sequence of moves *)
let rec isValidSeq (pos: pos) (xs: pos list) (ms: move list) : bool =
  match ms with
  | [] -> true  (*If No more moves then true which indicates the sequence is valid*)
  | m :: ms' ->
      let n = next pos m in  (*The next position is calculated after the current move*)
      let l = next n m in  (*Calculate the position after moving over the next position*)
      (*To check if the following conditions are satisfied: 
        If the position n is within bounds
      the position l after jumping over n is within bounds
      The next position n is occupied by an opponents piece and if position l isnt occupied by any piece*)
      if in_bounds n && in_bounds l && is_opp n xs && not (exists l xs) then
          let xs' = filter n xs in 
          isValidSeq l xs' ms' (*Recursively validate the remaining moves*)
        else 
          false

  


isValidSeq (3, 4) [(4, 5); (6, 5)] [NE; SE];;

(* b (6 marks) *)
type pos = int * int;;
type move = NE | NW | SE | SW

let next (x, y) = function
  | NE -> (x + 1, y + 1) (* If the move is NE (North-East), increment both x and y by 1 *)
  | NW -> (x - 1, y + 1)  (* If the move is NW (North-West), decrement x by 1 and increment y by 1 *)
  | SE -> (x + 1, y - 1)  (* If the move is SE (South-East), increment  x by 1 and decrement y by 1 *)
  | SW -> (x - 1, y - 1)  (* If the move is SW (South-West), decrement both x and y by 1 *)

(* Check if a position exists in a list *)
  let rec exists (x, y) = function
| [] -> false (* the list being empty indicates the position doesnt exist in the list*)
| (a, b) :: xs -> (x = a && y = b) || exists (x, y) xs


(* Check if a position is occupied by an opponent *)
let is_opp (x, y) ys =
  (* Call the 'exists' function to check if the position (x, y) is in the list 'ys' *)
  exists (x, y) ys

  (* filter : ('a -> bool) -> 'a list -> 'a list *)

(* The filter function takes a predicate 'f' and a list 'ys',
   and returns a list of elements that satisfy 'f'. *)
let rec filter f ys =
  match ys with
  | [] -> []  (* Return an empty list if 'ys' is empty *)
  | x :: xs ->  (* Split the list into head 'x' and tail 'xs' *)
      if f x  (* Check if 'x' satisfies 'f' *)
      then x :: filter f xs  (* Include 'x' and filter the rest of 'xs' *)
      else filter f xs  (* Skip 'x' and filter the rest of 'xs' *)

    
(*The map function is responsible for taking a function f and a list 
and returns a new list with f applied to each element of the original list*)
let rec map f = function
  | [] -> [] (*Return empty if the list is empty*)
  | x :: xs -> (*Split the list into x for head and xs for tail*)
    (f x) :: (map f xs) (*Apply f to x and add the result to the mapped xs *)

  
(*The flatten function takes a lists of lists and appends it onto a single list*)
let rec flatten = function
  | [] -> [] (*If the list is empty return an empty list*)
  | x :: xs -> x @ (flatten xs);; (*Append the head list x onto the tail list xs which are flattened *)

(* remove : pos -> pos list -> pos list *)

(* The remove function takes a position 'px, py' and 
   a list of positions, and returns a list with 'px, py' removed. *)
   let rec remove (px, py) = function
   | [] -> []  (* If the list is empty, return an empty list *)
   | (x, y) :: xs ->  (* Split the list into head '(x, y)' and tail 'xs' *)
       if (px = x && py = y)  (* Check if the head position matches 'px, py' *)
       then remove (px, py) xs  (* Skip the matching head and process the rest of 'xs' *)
       else (x, y) :: remove (px, py) xs  (* Include the head and remove from the rest of 'xs' *)
 

(* allMoves : pos -> pos list -> move list list *)
(*The allMoves function generates all valid sequences starting from position p and considering a ps represnting the opponents position*)
let rec allMoves (p : pos) (ps : pos list) : move list list =
  (*Find all the valid moves starting from the current position p.
  A move is valid if the next position n after move m has an opponents piece
  The position 'l' after jumping over 'n' is not occupied by an opponent.  
     *)
  let valid_moves = filter (fun m ->
    let n = next p m in (*Get the next position after move m*)
    let l = next n m in  (* Calculate the position after jumping over the opponent *)
    if is_opp n ps && not (is_opp l ps) then true (* Remove the opponent at position 'n' from the list of opponent positions *)
    else false
  ) [NE; NW; SE; SW] in (*List of all the possible move position direction*)
  flatten (map (fun m ->
    let n = next p m in
    let l = next n m in
    let ps' = remove n ps in (* Remove the opponent at position 'n' from the list of opponent positions *)
    let next_moves = allMoves l ps' in
    if next_moves = [] then [[m]] else map (fun seq -> m :: seq) next_moves
  ) valid_moves)




allMoves (3, 4) [(4, 5); (6, 5)];;
allMoves (3, 4) [(4, 5); (4, 7); (5, 1); (6, 5)]

