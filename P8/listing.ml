(* from0to n = [0; 1; 2; ... ; n] 
  provoca una excepción Failure si n < 0 *)
  let from0to n =
  let rec aux i acc =
    if i > n then acc
    else aux (i + 1) (i :: acc)
  in
  if n < 0 then raise (Failure "from0to") else List.rev (aux 0 [])

(* to0from n = [n; n-1; ... ; 0] 
    provoca una excepción Failure si n < 0 *)
let to0from n =
  let rec aux i acc =
    if i < 0 then acc
    else aux (i - 1) (i :: acc)
  in
  if n < 0 then raise (Failure "to0from") else aux n []

(* pair x [y1; y2; ...; yn] = [(x, y1); (x, y2); ... ; (x, yn)] *)
let pair x lst =
  let rec aux l acc =
    match l with
    | [] -> acc
    | hd :: tl -> aux tl ((x, hd) :: acc)
  in
  List.rev (aux lst [])

(* remove_first x l devuelve una lista como la l, pero sin la primera aparición de x. *)
let remove_first x lst =
  let rec aux l found acc =
    match l with
    | [] -> List.rev acc
    | hd :: tl ->
        if not found && hd = x then aux tl true acc
        else aux tl found (hd :: acc)
  in
  aux lst false []

(* remove_all x l devuelve una lista como la l, en la que han desaparecido todas las apariciones del valor x *)
let remove_all x lst =
  let rec aux l acc =
    match l with
    | [] -> List.rev acc
    | hd :: tl -> 
        if hd = x then aux tl acc
        else aux tl (hd :: acc)
  in
  aux lst []

(* ldif l1 l2 devuelve una lista como l1, pero de la que han desaparecido todas las apariciones de los valores que aparecen en l2 *)
let ldif l1 l2 =
  let rec aux l acc =
    match l with
    | [] -> List.rev acc
    | hd :: tl ->
        if List.mem hd l2 then aux tl acc
        else aux tl (hd :: acc)
  in
  aux l1 []
