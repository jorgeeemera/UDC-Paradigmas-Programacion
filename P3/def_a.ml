let pi = 2. *. asin 1.;;

let e = exp 1.;;

let max_int_f = float_of_int max_int;;

let per r = 2. *. pi *. r;;

let area r = pi *. r ** 2.;;

let next_char c = char_of_int (int_of_char c + 1);;

let absf f = if f > 0. then f else -.f;;

let odd x = not (x mod 2 = 0);;

let next5mult x = x + (5 - x mod 5);;

let is_letter c = (c >= 'a' && c <= 'z');;

let string_of_bool s = if s then "verdadero" else "falso";;
