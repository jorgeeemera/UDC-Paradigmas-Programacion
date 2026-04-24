let mcm x y =
  if x = 0 || y = 0 then 0
  else abs (x / (mcd x y)) * y  (* Se realiza la división antes de la multiplicación para evitar desbordamientos *)

(* Función mejorada para calcular el MCM, verificando los límites *)
let mcm' x y =
  if x <= 0 || y <= 0 then -1  (* Verifica si los argumentos son positivos *)
  else
    let mcd_val = mcd x y in
    let result = abs (x / mcd_val) * y in  (* Evita overflow al dividir primero *)
    if result < 0 || result > max_int then -1  (* Verifica si el resultado supera max_int *)
    else result
