(* Excepción cuando no se encuentra solución *)
exception Not_found

(* Verifica si una posición está en el tablero *)
let is_valid_pos (i, j) = 
  i >= 1 && j >= 1

(* Verifica si un movimiento es válido para la reina *)
let is_valid_move (x1, y1) (x2, y2) =
  x1 = x2 || y1 = y2 || abs (x2 - x1) = abs (y2 - y1)

(* Comprueba si hay una pieza entre dos posiciones (bloqueo) *)
let is_blocked (x1, y1) (x2, y2) blocked_positions =
  let rec check_line x1 y1 dx dy =
    let x = x1 + dx in
    let y = y1 + dy in
    if (x, y) = (x2, y2) then false
    else if List.mem (x, y) blocked_positions then true
    else check_line x y dx dy
  in
  if x1 = x2 && y1 = y2 then false
  else if x1 = x2 then
    let dy = if y2 > y1 then 1 else -1 in
    check_line x1 y1 0 dy
  else if y1 = y2 then
    let dx = if x2 > x1 then 1 else -1 in
    check_line x1 y1 dx 0
  else if abs (x2 - x1) = abs (y2 - y1) then
    let dx = if x2 > x1 then 1 else -1 in
    let dy = if y2 > y1 then 1 else -1 in
    check_line x1 y1 dx dy
  else true

(* Encuentra todos los peones alcanzables desde una posición *)
let get_valid_moves pos peones =
  List.filter (fun peon ->
    is_valid_move pos peon &&
    not (is_blocked pos peon (List.filter ((<>) peon) peones))
  ) peones

(* Calcula el coste total de un camino *)
let calculate_path_cost coste path =
  let rec aux acc = function
    | [] | [_] -> acc
    | a :: b :: rest -> aux (acc + coste a b) (b :: rest)
  in aux 0 path

(* Encuentra el camino de menor coste *)
let rec find_min_cost_path coste current_pos remaining_peones path best_solution best_cost =
  if remaining_peones = [] then
    let current_path = List.rev (current_pos :: path) in
    let current_cost = calculate_path_cost coste current_path in
    match best_cost with
    | None -> Some (current_path, current_cost)
    | Some bc when current_cost < bc -> Some (current_path, current_cost)
    | _ -> best_solution
  else
    let valid_moves = get_valid_moves current_pos remaining_peones in
    if valid_moves = [] then
      best_solution
    else
      let rec try_moves moves current_best current_best_cost =
        match moves with
        | [] -> current_best
        | next :: rest ->
            let new_remaining = List.filter ((<>) next) remaining_peones in
            let result = find_min_cost_path coste next new_remaining 
                        (current_pos :: path) 
                        current_best 
                        current_best_cost in
            match result with
            | Some (path', cost') -> try_moves rest (Some path') (Some cost')
            | None -> try_moves rest current_best current_best_cost
      in
      try_moves valid_moves best_solution best_cost

(* Función principal *)
let lazy_queen coste q_pos peones =
  match find_min_cost_path coste q_pos peones [] None None with
  | Some (path, _) -> path
  | None -> raise Not_found