(* Verifica si un estado es estable *)
let is_stable (p1, p2, p3) =
  (* Verifica que una lista esté ordenada de menor a mayor *)
  let rec check_post = function
    | [] | [_] -> true
    | x :: y :: rest -> x < y && check_post (y :: rest)
  in
  
  (* Verifica que todos los números sean consecutivos del 1 al n *)
  let all_discs = List.sort compare (List.concat [p1; p2; p3]) in
  let rec check_sequence curr = function
    | [] -> true
    | h :: t -> h = curr && check_sequence (curr + 1) t
  in
  
  (* Comprueba el orden en cada poste y la secuencia de números *)
  check_post p1 && check_post p2 && check_post p3 &&
  (all_discs = [] || check_sequence 1 all_discs)

(* Genera todos los estados estables posibles para un juego con n discos *)
let all_states n =
  let rec aux current_n (p1, p2, p3) =
    if current_n = 0 then
      if is_stable (p1, p2, p3) then [(p1, p2, p3)] else []
    else
      List.concat (
        List.map (fun d ->
          let remaining = current_n - 1 in
          aux remaining (d :: p1, p2, p3) @
          aux remaining (p1, d :: p2, p3) @
          aux remaining (p1, p2, d :: p3)
        ) [current_n]
      )
  in
  aux n ([], [], [])

(* Definición del tipo move *)
type move = LtoC | LtoR | CtoL | CtoR | RtoL | RtoC

(* Realiza un movimiento válido en el estado actual del juego *)
let move (p1, p2, p3) mv =
  if not (is_stable (p1, p2, p3)) then 
    raise (Invalid_argument "move")
  else
    match mv with
    | LtoC -> 
        (match p1 with
         | [] -> raise (Invalid_argument "move")
         | x :: xs -> 
             match p2 with
             | h :: _ when x > h -> raise (Invalid_argument "move")
             | _ -> (xs, x :: p2, p3))
    | LtoR -> 
        (match p1 with
         | [] -> raise (Invalid_argument "move")
         | x :: xs -> 
             match p3 with
             | h :: _ when x > h -> raise (Invalid_argument "move")
             | _ -> (xs, p2, x :: p3))
    | CtoL -> 
        (match p2 with
         | [] -> raise (Invalid_argument "move")
         | x :: xs -> 
             match p1 with
             | h :: _ when x > h -> raise (Invalid_argument "move")
             | _ -> (x :: p1, xs, p3))
    | CtoR -> 
        (match p2 with
         | [] -> raise (Invalid_argument "move")
         | x :: xs -> 
             match p3 with
             | h :: _ when x > h -> raise (Invalid_argument "move")
             | _ -> (p1, xs, x :: p3))
    | RtoL -> 
        (match p3 with
         | [] -> raise (Invalid_argument "move")
         | x :: xs -> 
             match p1 with
             | h :: _ when x > h -> raise (Invalid_argument "move")
             | _ -> (x :: p1, p2, xs))
    | RtoC -> 
        (match p3 with
         | [] -> raise (Invalid_argument "move")
         | x :: xs -> 
             match p2 with
             | h :: _ when x > h -> raise (Invalid_argument "move")
             | _ -> (p1, x :: p2, xs))

(* Aplica una secuencia de movimientos a un estado inicial *)
let move_sequence ini moves =
  try
    let rec aux state = function
      | [] -> state
      | m :: rest -> aux (move state m) rest
    in
    if not (is_stable ini) then 
      raise (Invalid_argument "move_sequence")
    else
      aux ini moves
  with Invalid_argument _ -> 
    raise (Invalid_argument "move_sequence")