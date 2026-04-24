let rec binstr_of_int n =
  if n = 0 then "0"  (* Devolver "0" si n es 0 *)
  else if n = 1 then "1"  (* Caso base para 1 *)
  else if n mod 2 = 0 then binstr_of_int (n / 2) ^ "0" (* Si n mod 2 (binario) es 0, 
  aplicas la función al número anterior y añades un 0*)
  else binstr_of_int (n / 2) ^ "1" (* Si n mod 2 no es 0, aplicas la función al número 
  anterior y añades un 1 *)

(* Ejemplos -> 5: 
5, no es ni 0, ni 1, ni mod 2 es igual a 0, por lo tanto, último caso:
5 / 2 -> 2 (al ser división entera), haces la división, y añades un 1. 
2 mod 2 = 0, por lo tanto, añades un 0 y aplicas la función al 2 / 2 -> 1.
Por ser 1, añades el 1 a la cadena, por lo tanto: 101 *)

(* Ejemplos -> 10:
10, mod 2 es igual a 0, por lo tanto, añades un 0, y aplicas la función a 10 / 2 -> 5:
5, no es ni 0, ni 1, ni mod 2 es igual a 0, por lo tanto, último caso:
5 / 2 -> 2 (al ser división entera), haces la división, y añades un 1.
2 mod 2 = 0, por lo tanto, añades un 0 y aplicas la función al 2 / 2 -> 1.
Por ser 1, añades el 1 a la cadena, por lo tanto: 1010 *)

let rec int_of_binstr s =
  if s = "0" then 0
  else if s = "1" then 1
  else
    let len = String.length s in
    let last_digit = String.sub s (len - 1) 1 in
    let rest = String.sub s 0 (len - 1) in
    (int_of_binstr rest) * 2 + (int_of_binstr last_digit)

let rec int_of_binstr' s =
  (* Remueve los espacios en blanco de la cadena *)
  let s_no_spaces = String.concat "" (String.split_on_char ' ' s) in
  if s_no_spaces = "0" then 0
  else if s_no_spaces = "1" then 1
  else
    let len = String.length s_no_spaces in
    let last_digit = String.sub s_no_spaces (len - 1) 1 in
    let rest = String.sub s_no_spaces 0 (len - 1) in
    (int_of_binstr' rest) * 2 + (int_of_binstr' last_digit)


