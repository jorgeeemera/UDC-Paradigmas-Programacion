let knight_moves = [
  (-2, -1); (-2, 1); (-1, -2); (-1, 2);
  (1, -2); (1, 2); (2, -1); (2, 1)
]

let is_valid_pos n (i, j) =
  i >= 1 && i <= n && j >= 1 && j <= n

let has_duplicates lst =
  let sorted = List.sort compare lst in
  let rec check = function
    | [] | [_] -> false
    | x :: y :: rest -> x = y || check (y :: rest)
  in check sorted

let validate_input n peones =
  if n < 1 then
    raise (Invalid_argument "galopada")
  else if has_duplicates peones then
    raise (Invalid_argument "galopada")
  else if not (List.for_all (is_valid_pos n) peones) then
    raise (Invalid_argument "galopada")

let add_pos (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

let get_valid_moves n pos unvisited =
  List.filter
    (fun dest -> 
      let is_knight_move = List.exists 
        (fun move -> add_pos pos move = dest) 
        knight_moves
      in
      is_valid_pos n dest && List.mem dest unvisited && is_knight_move)
    unvisited

let rec find_sequence pos unvisited path =
  if unvisited = [] then
    Some (List.rev (pos :: path))
  else
    let valid_moves = get_valid_moves (List.length path + List.length unvisited + 1) pos unvisited in
    try_moves pos unvisited path valid_moves
    
and try_moves pos unvisited path = function
  | [] -> None
  | next :: rest ->
      let new_unvisited = List.filter ((<>) next) unvisited in
      match find_sequence next new_unvisited (pos :: path) with
      | Some solution -> Some solution
      | None -> try_moves pos unvisited path rest

let rec try_starting_pos n peones i j =
  if i > n then None
  else if j > n then try_starting_pos n peones (i + 1) 1
  else
    let pos = (i, j) in
    if not (List.mem pos peones) then
      match find_sequence pos peones [] with
      | Some path -> Some path
      | None -> try_starting_pos n peones i (j + 1)
    else
      try_starting_pos n peones i (j + 1)

let galopada n peones =
  validate_input n peones;
  match try_starting_pos n peones 1 1 with
  | Some path -> path
  | None -> raise Not_found