exception Invalid_argument of string

let dijkstra graph start goal =
  let n = Array.length graph in
  
  if n = 0 then raise (Invalid_argument "dijkstra");
  if start < 0 || start >= n || goal < 0 || goal >= n then 
    raise (Invalid_argument "dijkstra");
    
  let distances = Array.make n max_int in
  let previous = Array.make n None in
  let rec process_queue = function
    | [] -> ()
    | (dist, node) :: rest ->
        if dist <= distances.(node) then
          Array.iteri (fun neighbor weight ->
            match weight with
            | None -> ()
            | Some w when w >= 0 ->
                let new_dist = distances.(node) + w in
                if new_dist < distances.(neighbor) then begin
                  distances.(neighbor) <- new_dist;
                  previous.(neighbor) <- Some node;
                  process_queue ((new_dist, neighbor) :: rest)
                end
            | _ -> raise (Invalid_argument "dijkstra")
          ) graph.(node);
        process_queue rest
  in

  let rec build_path node acc =
    match previous.(node) with
    | None -> if node = start then node :: acc else []
    | Some prev -> build_path prev (node :: acc)
  in

  distances.(start) <- 0;
  process_queue [(0, start)];
  
  if distances.(goal) = max_int then None
  else Some (distances.(goal), build_path goal [])