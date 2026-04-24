let rec sumto = function 0 -> 0 | x -> x + sumto (x - 1);;

let rec exp2 = function 0 -> 1 | x -> 2 * exp2 (x - 1);;

let rec num_cifras x =
  if abs x < 10 then 1
  else 1 + num_cifras (abs (x / 10));;  (* sumamos 1 y eliminamos la última cifra (x / 10) hasta llegar al caso base *)


let rec sum_cifras n = 
  if n < 10 && n > -10 then abs n 
  else abs (n mod 10) + sum_cifras (n / 10);; (* n mod 10 selecciona el último número y lo suma al anterior -> (n / 10) *)
                                              (* 1234 -> 4 + 3 + 2 + 1*)


