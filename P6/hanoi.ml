(* Función auxiliar para calcular el poste "otro" *)
let otro ori des =
  6 - ori - des  (* Como los postes son 1, 2 y 3, la suma de todos ellos es siempre 6 *)

(* Función auxiliar para representar el movimiento de un disco entre dos postes *)
let move (ori, des) =
  " " ^ string_of_int ori ^ " ---2--> " ^ string_of_int des ^ " \n"


(* Función principal para resolver las Torres de Hanoi *)
let rec hanoi_rec n ori des =
  if n = 0 then ""  (* Caso base: si no hay discos, no hay movimientos *)
  else
    let otro_poste = otro ori des in  (* Calcula el poste auxiliar *)
    hanoi_rec (n-1) ori otro_poste ^  (* Mueve n-1 discos al poste auxiliar *)
    move (ori, des) ^             (* Mueve el disco n de ori a des *)
    hanoi_rec (n-1) otro_poste des    (* Mueve los n-1 discos del auxiliar a des *)


(* Función para manejar el caso en que el origen y destino sean iguales *)
let hanoi n ori des =
  if n = 0 || ori = des then "\n"  (* Si no hay discos o el origen y destino son iguales, no hay movimiento *)
  else hanoi_rec n ori des  (* Caso normal, llama a la función hanoi_rec *)


(* Función para imprimir los movimientos de las Torres de Hanoi *)
let print_hanoi n ori des =
  if n < 0 || ori < 1 || ori > 3 || des < 1 || des > 3 then
    print_endline " ** ERROR ** \n"  (* Valida que los parámetros sean correctos *)
  else
    print_endline (" =========== \n" ^ 
                   hanoi n ori des ^   (* Llama a la función hanoi y genera los movimientos *)
                   " =========== \n")


(* Función para calcular el enésimo movimiento *)
let rec nth_hanoi_move n total_disks ori des =
  if total_disks = 0 then (0, 0)  (* Caso base: sin discos no hay movimientos *)
  else
    let otro_poste = otro ori des in
    let half_moves = (1 lsl (total_disks - 1)) - 1 in  (* Calcula el número de movimientos en la primera mitad *)
    if n <= half_moves then nth_hanoi_move n (total_disks - 1) ori otro_poste  (* Si está en la primera mitad *)
    else if n = half_moves + 1 then (ori, des)  (* Si es el movimiento del disco más grande *)
    else nth_hanoi_move (n - half_moves - 1) (total_disks - 1) otro_poste des  (* Si está en la segunda mitad *)


(* Función crono para medir el tiempo de ejecución de una función *)
let crono f x =
  let t = Sys.time () in  (* Captura el tiempo inicial *)
  let _ = f x in          (* Ejecuta la función f con el argumento x *)
  Sys.time () -. t        (* Calcula la diferencia de tiempo *)
;;
